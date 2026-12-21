module

public import AppFrame.Sql
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Patchable.Core
public import AppFrame.Sqlite.Codec
public import AppFrame.Sqlite.Defaults

namespace AppFrame.Sqlite.Patch

open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Patchable
open AppFrame.Sqlite (encodeStorageValue physicalType quoteIdent quoteTable)

private def buildResultCols (table : TableSchema) (returningCols : List String) :
    Except PatchError (Array ResultColumn) := do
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

private def buildDiagnostic {M : Type} [Patchable M]
    (target : Target) (patches : Array (Patchable.Patch M)) (missingOrdinals : Array Nat) :
    Except PlanError (Array Statement) := do
  let table := Patchable.table M
  let tblIdent ← quoteTable table
  let pkCols := Patchable.pkColumns M
  let wgCols := Patchable.writeGuardColumns M
  if pkCols.isEmpty then
    return #[]
  let selectSql := pkCols.map (fun (c, _) => quoteIdent c) |> ", ".intercalate
  let resultCols : Array ResultColumn := pkCols.toArray.map fun (c, ty) =>
    { alias := c, sqlType := ty, nullable := false }

  let mut stmts : Array Statement := #[]
  for idx in missingOrdinals do
    if let some p := patches[idx]? then
      let pkVals := Patchable.encodePk (M := M) p
      let wgVals := Patchable.encodeWriteGuards (M := M) p
      let mut binds : Array Bind := #[]
      let mut whereClauses : Array String := #[]
      for ((col, ty), v) in pkCols.zip pkVals.toList do
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          let enc ← match encodeStorageValue v (some ty) with
            | .ok sv => pure sv
            | .error err => throw (.invalidPlan err)
          binds := binds.push (.const enc)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
      for ((col, ty), vOpt) in wgCols.zip wgVals.toList do
        if let some v := vOpt then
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

private def reorderByKeys {α : Type} (expectedKeys : Array String)
    (rows : Array (Option Nat × SqlRow)) (decodeWithKey : SqlRow → Except String (String × α)) :
    Except String (Array α) := do
  let mut byKey : Array (String × α) := Array.mkEmpty rows.size
  for (_, row) in rows do
    let (k, v) ← decodeWithKey row
    if byKey.any (·.1 == k) then
      throw s!"duplicate returned key '{k}' from patch"
    byKey := byKey.push (k, v)
  let mut ordered : Array α := Array.mkEmpty expectedKeys.size
  for ek in expectedKeys do
    match byKey.find? (·.1 == ek) with
    | some (_, v) => ordered := ordered.push v
    | none => throw s!"missing returned row for key '{ek}'"
  return ordered

private def buildPatchPlan {M α : Type} [Patchable M]
    (target : Target)
    (patches : Array (Patchable.Patch M))
    (returningCols : List String)
    (decodeWithKey : SqlRow → Except String (String × α))
    (limits : PatchLimits := {}) : Except PatchError (PatchPlan α) := do
  checkBatchPreconditions (M := M) patches limits
  let table := Patchable.table M
  let pkCols := Patchable.pkColumns M
  let wgCols := Patchable.writeGuardColumns M
  let patchCols := Patchable.patchColumns M
  let versionCol? := Patchable.versionColumn M
  let entityName := Patchable.entityName M
  let resolver := Patchable.defaultResolver M
  if pkCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no primary key columns")
  if patchCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no patchable columns")
  if returningCols.isEmpty then
    throw (.sqlError s!"model '{entityName}' has no RETURNING columns")

  let tblIdent ← match quoteTable table with
    | .ok t => pure t
    | .error pe => throw (.planError pe)

  for tc in table.columns do
    if let .error pe := physicalType entityName tc.name tc.sqlType then
      throw (.planError pe)

  -- Resolve UpdatedAt defaults for SQLite upfront
  let mut resolvedDefaults : Array (Option Defaults.SqliteDefault) := Array.mkEmpty patchCols.length
  for spec in patchCols do
    if spec.isUpdatedAt then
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
    else
      resolvedDefaults := resolvedDefaults.push none

  let resultColumns ← buildResultCols table returningCols
  let retSql := returningCols.map quoteIdent |> ", ".intercalate

  let mut slots : Array GenSlot := #[]
  let mut steps : Array WriteStep := Array.mkEmpty patches.size

  for rowIdx in [:patches.size] do
    let some item := patches[rowIdx]?
      | throw (.sqlError "patch row index out of bounds")
    let encoded := Patchable.encodePatchCells (M := M) item
    if encoded.size != patchCols.length then
      throw (.sqlError s!"encoded patch length {encoded.size} does not match patch column count {patchCols.length}")

    let mut setClauses : Array String := #[]
    let mut binds : Array Bind := #[]

    for colIdx in [:patchCols.length] do
      let some spec := patchCols[colIdx]?
        | throw (.sqlError "patch column index out of bounds")
      match encoded[colIdx]! with
      | some v =>
        let enc ← match encodeStorageValue v (some spec.sqlType) with
          | .ok sv => pure sv
          | .error err => throw (.sqlError err)
        binds := binds.push (.const enc)
        setClauses := setClauses.push s!"{quoteIdent spec.name} = ?"
      | none =>
        if spec.isUpdatedAt then
          match resolvedDefaults[colIdx]! with
          | some (.sqlExpr expr) =>
            setClauses := setClauses.push s!"{quoteIdent spec.name} = {expr}"
          | some (.rawSqlExpr expr) =>
            setClauses := setClauses.push s!"{quoteIdent spec.name} = ({expr})"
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
            binds := binds.push (makeEncodedSlotBind slotIdx s!"{entityName}.{spec.name}" spec.sqlType)
            setClauses := setClauses.push s!"{quoteIdent spec.name} = ?"
          | none => pure ()

    if let some vc := versionCol? then
      setClauses := setClauses.push s!"{quoteIdent vc} = {quoteIdent vc} + 1"

    let pkVals := Patchable.encodePk (M := M) item
    if pkVals.size != pkCols.length then
      throw (.sqlError s!"encoded PK length {pkVals.size} does not match PK column count {pkCols.length}")
    let wgVals := Patchable.encodeWriteGuards (M := M) item
    if wgVals.size != wgCols.length then
      throw (.sqlError s!"encoded write-guard length {wgVals.size} does not match write-guard column count {wgCols.length}")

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
    for ((col, ty), vOpt) in wgCols.zip wgVals.toList do
      if let some v := vOpt then
        if v == .null then
          whereClauses := whereClauses.push s!"{quoteIdent col} IS NULL"
        else
          let enc ← match encodeStorageValue v (some ty) with
            | .ok sv => pure sv
            | .error err => throw (.sqlError err)
          binds := binds.push (.const enc)
          whereClauses := whereClauses.push s!"{quoteIdent col} = ?"
    if let some vc := versionCol? then
      let some verVal := Patchable.encodeVersion? (M := M) item
        | throw (.sqlError s!"model '{entityName}' is versioned but encodeVersion? returned none")
      let enc ← match encodeStorageValue verVal (some .int64) with
        | .ok sv => pure sv
        | .error err => throw (.sqlError err)
      binds := binds.push (.const enc)
      whereClauses := whereClauses.push s!"{quoteIdent vc} = ?"

    if binds.size > target.bindBudget then
      throw (.planError (.bindBudgetExceeded .sqlite binds.size target.bindBudget))

    let setSql := ", ".intercalate setClauses.toList
    let whereSql := " AND ".intercalate whereClauses.toList
    let sql := s!"UPDATE {tblIdent} SET {setSql} WHERE {whereSql} RETURNING {retSql}"
    steps := steps.push (.statement { sql, binds, resultColumns } (rowIndex? := some rowIdx))

  let expectedKeys := patches.map fun p =>
    Patchable.keyToString (M := M) (Patchable.extractKey (M := M) p)
  let isVersioned := versionCol?.isSome

  return {
    plan := {
      target
      slots
      defaultResolver := resolver
      steps
      expectedCount := patches.size
      expectedKeys
      extractRowKey? := some fun row => (·.1) <$> decodeWithKey row
      hasVersionCheck := isVersioned
      diagnostics? := if isVersioned then some (buildDiagnostic (M := M) target patches) else none
      decodeResult := fun rows => reorderByKeys expectedKeys rows decodeWithKey
    }
  }

/-- Plan a SQLite batch patch returning `Patchable.Result M`. -/
public def planPatch {M : Type} [Patchable M]
    (target : Target) (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan (Patchable.Result M)) :=
  let pkCols := (Patchable.pkColumns M).map (·.1)
  let retCols := match Patchable.versionColumn M with
    | some vc => pkCols ++ [vc]
    | none => pkCols
  buildPatchPlan target patches retCols (fun row => do
    let res ← Patchable.decodeResult (M := M) row
    let k := Patchable.keyToString (M := M) (Patchable.extractKeyFromResult (M := M) res)
    return (k, res)) limits

/-- Plan a SQLite batch patch returning full `M` models via `RETURNING`. -/
public def planPatchReturning {M : Type} [Patchable M]
    (target : Target) (patches : Array (Patchable.Patch M)) (limits : PatchLimits := {}) :
    Except PatchError (PatchPlan M) :=
  let allCols := (Patchable.table M).columns.map (·.name)
  buildPatchPlan target patches allCols (fun row => do
    let m ← Patchable.decodeRow (M := M) row
    match Patchable.extractKeyFromRow (M := M) m with
    | some k => return (Patchable.keyToString (M := M) k, m)
    | none => throw s!"Could not extract key from patched '{Patchable.entityName M}' row") limits

end AppFrame.Sqlite.Patch
