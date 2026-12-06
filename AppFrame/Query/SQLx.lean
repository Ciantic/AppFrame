module

public import AppFrame.Query
public import AppFrame.SQLx.Core

namespace AppFrame.SQLx

open AppFrame.Postgres (SqlRow SqlValue TableSchema)
open AppFrame.Query

private def liftExcept {α : Type} : Except String α → IO α
  | .ok v => pure v
  | .error err => throw <| IO.userError err

private def collectJoinColsForIncludes (tableName : String) (graph : QueryGraph)
    (incs : List (String × RawInclude)) : Except String (List String) := do
  let mut cols : List String := []
  for (relName, _) in incs do
    let some rel := graph.findRelation? tableName relName
      | .error s!"unknown or non-includable relation '{relName}' on '{tableName}'"
    for (localCol, _) in rel.joinColumns do
      if !(cols.contains localCol) then
        cols := cols ++ [localCol]
  return cols

private partial def loadIncludesForRows (tx : TxNestable) (graph : QueryGraph)
    (limits : QueryLimits) (depth : Nat) (parentTable : TableSchema)
    (parentRows : Array SqlRow) (incs : List (String × RawInclude)) :
    IO (Array (List (String × Lean.Json))) := do
  let mut perRowIncludes : Array (List (String × Lean.Json)) := Array.replicate parentRows.size []
  if incs.isEmpty || parentRows.isEmpty then
    return perRowIncludes
  if depth >= limits.maxIncludeDepth then
    throw <| IO.userError s!"include nesting exceeds maxIncludeDepth ({limits.maxIncludeDepth})"

  let fetcher : RowFetcher := fun sql params => tx.query sql params

  for (relName, incNode) in incs do
    let some rel := graph.findRelation? parentTable.name relName
      | throw <| IO.userError s!"unknown or non-includable relation '{relName}' on '{parentTable.name}'"
    let some dstTable := graph.findTable? rel.dstTable
      | throw <| IO.userError s!"target table '{rel.dstTable}' for relation '{relName}' is not registered in QueryGraph"
    let (childRawQuery, isMany) := match incNode with
      | .ref sel nested => (RawQuery.mk sel nested [] [] none none, false)
      | .many cq => (cq, true)
    let childExtraCols ← liftExcept <| collectJoinColsForIncludes dstTable.table.name graph childRawQuery.includes
    let (rowKeys, childRows) ← fetchChildBatch
      (fetcher := fetcher)
      (limits := limits)
      (dstTable := dstTable.table)
      (dstCols := dstTable.columns)
      (joinColumns := rel.joinColumns)
      (parentRows := parentRows)
      (childQuery := childRawQuery)
      (isMany := isMany)
      (extraSelectCols := childExtraCols)

    if childRows.isEmpty then
      let emptyVal : Lean.Json ← match rel.cardinality with
        | .many => pure (Lean.Json.arr #[])
        | .optionalOne => pure Lean.Json.null
        | .one =>
          if rowKeys.any Option.isSome then
            throw <| IO.userError s!"missing required related row for relation '{relName}' on '{parentTable.name}'"
          else
            throw <| IO.userError s!"missing non-null join key for required relation '{relName}' on '{parentTable.name}'"
      for i in [:parentRows.size] do
        perRowIncludes := perRowIncludes.modify i (· ++ [(relName, emptyVal)])
    else
      let targetJoinCols := rel.joinColumns.map (·.2)
      let childNestedIncludes ← loadIncludesForRows tx graph limits (depth + 1)
        dstTable.table childRows childRawQuery.includes
      let childSelected := childRawQuery.select.getD (dstTable.table.columns.map (·.name))

      let mut childPairs : Array (Option (Array SqlValue) × Lean.Json) := #[]
      for i in [:childRows.size] do
        let crow := childRows[i]!
        let ckey := extractRowJoinKey crow targetJoinCols
        let cjson ← liftExcept <| dstTable.decodeProjectionJson crow childSelected childNestedIncludes[i]!
        childPairs := childPairs.push (ckey, cjson)

      for pIdx in [:parentRows.size] do
        let attached ← match rowKeys[pIdx]! with
          | none =>
            match rel.cardinality with
            | .many => pure (Lean.Json.arr #[])
            | .optionalOne => pure Lean.Json.null
            | .one => throw <| IO.userError s!"missing non-null join key for required relation '{relName}' on '{parentTable.name}'"
          | some pKey =>
            let matched := childPairs.filterMap fun (ckeyOpt, cjson) =>
              match ckeyOpt with
              | some ckey => if sqlTupleEq pKey ckey then some cjson else none
              | none => none
            match rel.cardinality with
            | .many => pure (Lean.Json.arr matched)
            | .optionalOne => pure (matched[0]?.getD Lean.Json.null)
            | .one =>
              match matched[0]? with
              | some c => pure c
              | none => throw <| IO.userError s!"missing required related row for relation '{relName}' on '{parentTable.name}'"
        perRowIncludes := perRowIncludes.modify pIdx (· ++ [(relName, attached)])

  return perRowIncludes

/-- Execute a `Query M` and decode full `M` rows. Rejects partial `select` or `include`. -/
public def TxNestable.queryModels {M : Type} [Queryable M] (self : TxNestable)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) := do
  if q.raw.select.isSome then
    throw <| IO.userError "queryModels does not support partial `select`; use `queryProjections`"
  if !q.raw.includes.isEmpty then
    throw <| IO.userError "queryModels does not support `include`; use `queryProjections`"
  let rendered ← liftExcept <| q.renderSql (limits := limits)
  let rows ← self.query rendered.sql rendered.params
  rows.mapM (fun r => liftExcept (@Queryable.decodeRow M _ r))

/-- Execute a `Query M` on a `Pool` and decode full `M` rows. -/
public def Pool.queryModels {M : Type} [Queryable M] (pool : Pool)
    (q : Query M) (limits : QueryLimits := {}) : IO (Array M) :=
  (TxNestable.fromPool pool).queryModels q limits

/-- Execute a `Query M` (supporting partial `select` and batched split-query `include`s)
and return `Queryable.Projection M` values. -/
public def TxNestable.queryProjections {M : Type} [Queryable M] (self : TxNestable)
    (q : Query M) (graph : QueryGraph := {}) (limits : QueryLimits := {}) :
    IO (Array (Queryable.Projection M)) := do
  let schema := Queryable.table M
  let extraCols ← liftExcept <| collectJoinColsForIncludes schema.name graph q.raw.includes
  let rendered ← liftExcept <| q.renderSql (extraSelectCols := extraCols) (limits := limits)
  let parentRows ← self.query rendered.sql rendered.params
  let perRowIncludes ← loadIncludesForRows self graph limits 0 schema parentRows q.raw.includes
  let requestedSelect := q.raw.select.getD (schema.columns.map (·.name))
  let mut out : Array (Queryable.Projection M) := #[]
  for i in [:parentRows.size] do
    let proj ← liftExcept <| @Queryable.decodeProjection M _ parentRows[i]! requestedSelect perRowIncludes[i]!
    out := out.push proj
  return out

/-- Execute a `Query M` on a `Pool` and return `Queryable.Projection M` values. -/
public def Pool.queryProjections {M : Type} [Queryable M] (pool : Pool)
    (q : Query M) (graph : QueryGraph := {}) (limits : QueryLimits := {}) :
    IO (Array (Queryable.Projection M)) :=
  (TxNestable.fromPool pool).queryProjections q graph limits

/-- Execute a `Query M` and project rows directly into a custom DTO `Dto` (`@[projection_of M]`),
loading any nested relation fields in batched split-queries without `Present` or `Lean.Json` intermediaries. -/
public def TxNestable.queryInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (self : TxNestable) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) := do
  if q.raw.select.isSome then
    throw <| IO.userError "queryInto does not support manual `select`; the DTO defines the projected columns"
  let allowedRels := QueryProjection.relationNames M Dto
  for (relName, _) in q.raw.includes do
    if !(allowedRels.contains relName) then
      throw <| IO.userError s!"queryInto: include '{relName}' is not a relation field on DTO"
  let effRaw := q.raw.withSelect (some (QueryProjection.selectCols M Dto))
  let rendered ← liftExcept <| renderSelect
    (table := Queryable.table M)
    (cols := Queryable.columns M)
    (q := effRaw)
    (extraSelectCols := QueryProjection.extraJoinCols M Dto)
    (limits := limits)
  let parentRows ← self.query rendered.sql rendered.params
  QueryProjection.loadRows (M := M) (Dto := Dto)
    (fun sql params => self.query sql params) limits 0 parentRows q.raw.includes

/-- Execute a `Query M` on a `Pool` and project rows directly into a custom DTO `Dto`. -/
public def Pool.queryInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (pool : Pool) (q : Query M) (limits : QueryLimits := {}) : IO (Array Dto) :=
  (TxNestable.fromPool pool).queryInto Dto q limits

end AppFrame.SQLx
