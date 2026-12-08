module

import all Init.System.ST
public import AppFrame.Repository.Queryable.Core
public import AppFrame.Repository.Queryable.Graph
public import AppFrame.Repository.Queryable.Sql
public import AppFrame.Repository.Queryable.Projection

namespace AppFrame.Repository.Queryable

open AppFrame.Postgres (SqlRow SqlValue)

private def liftPlanExcept {α : Type} : Except String α → IO α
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

private partial def loadIncludesForRows (fetcher : RowFetcher) (graph : QueryGraph)
    (limits : QueryLimits) (depth : Nat) (parentSourceName : String)
    (parentRows : Array SqlRow) (incs : List (String × RawInclude)) :
    IO (Array (List (String × Lean.Json))) := do
  let mut perRowIncludes : Array (List (String × Lean.Json)) := Array.replicate parentRows.size []
  if incs.isEmpty || parentRows.isEmpty then
    return perRowIncludes
  if depth >= limits.maxIncludeDepth then
    throw <| IO.userError s!"include nesting exceeds maxIncludeDepth ({limits.maxIncludeDepth})"

  for (relName, incNode) in incs do
    let some rel := graph.findRelation? parentSourceName relName
      | throw <| IO.userError s!"unknown or non-includable relation '{relName}' on '{parentSourceName}'"
    let some dstTable := graph.findTable? rel.dstTable
      | throw <| IO.userError s!"target table '{rel.dstTable}' for relation '{relName}' is not registered in QueryGraph"
    let (childRawQuery, isMany) := match incNode with
      | .ref sel nested => (RawQuery.mk sel nested [] [] none none, false)
      | .many cq => (cq, true)
    let childExtraCols ← liftPlanExcept <| collectJoinColsForIncludes dstTable.source.name graph childRawQuery.includes
    let (rowKeys, childRows) ← fetchChildBatch
      (fetcher := fetcher)
      (limits := limits)
      (dstSource := dstTable.source)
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
            throw <| IO.userError s!"missing required related row for relation '{relName}' on '{parentSourceName}'"
          else
            throw <| IO.userError s!"missing non-null join key for required relation '{relName}' on '{parentSourceName}'"
      for i in [:parentRows.size] do
        perRowIncludes := perRowIncludes.modify i (· ++ [(relName, emptyVal)])
    else
      let targetJoinCols := rel.joinColumns.map (·.2)
      let childNestedIncludes ← loadIncludesForRows fetcher graph limits (depth + 1)
        dstTable.source.name childRows childRawQuery.includes
      let childSelected := childRawQuery.select.getD (dstTable.columns.map (·.name))

      let mut childPairs : Array (Option (Array SqlValue) × Lean.Json) := #[]
      for i in [:childRows.size] do
        let crow := childRows[i]!
        let ckey := extractRowJoinKey crow targetJoinCols
        let cjson ← liftPlanExcept <| dstTable.decodeProjectionJson crow childSelected childNestedIncludes[i]!
        childPairs := childPairs.push (ckey, cjson)

      for pIdx in [:parentRows.size] do
        let attached ← match rowKeys[pIdx]! with
          | none =>
            match rel.cardinality with
            | .many => pure (Lean.Json.arr #[])
            | .optionalOne => pure Lean.Json.null
            | .one => throw <| IO.userError s!"missing non-null join key for required relation '{relName}' on '{parentSourceName}'"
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
              | none => throw <| IO.userError s!"missing required related row for relation '{relName}' on '{parentSourceName}'"
        perRowIncludes := perRowIncludes.modify pIdx (· ++ [(relName, attached)])

  return perRowIncludes

private partial def planIncludesForTable (graph : QueryGraph) (limits : QueryLimits)
    (depth : Nat) (parentPath : List String) (parentTableName : String)
    (incs : List (String × RawInclude)) : Except String (List PlannedChildQuery) := do
  if incs.isEmpty then
    return []
  if depth >= limits.maxIncludeDepth then
    .error s!"include nesting exceeds maxIncludeDepth ({limits.maxIncludeDepth})"
  let mut plans : List PlannedChildQuery := []
  for (relName, incNode) in incs do
    let some rel := graph.findRelation? parentTableName relName
      | .error s!"unknown or non-includable relation '{relName}' on '{parentTableName}'"
    let some dstTable := graph.findTable? rel.dstTable
      | .error s!"target table '{rel.dstTable}' for relation '{relName}' is not registered in QueryGraph"
    let (childRawQuery, isMany) := match incNode with
      | .ref sel nested => (RawQuery.mk sel nested [] [] none none, false)
      | .many cq => (cq, true)
    let childExtraCols ← collectJoinColsForIncludes dstTable.source.name graph childRawQuery.includes
    let planned ← renderChildBatchPlan
      (source := dstTable.source)
      (cols := dstTable.columns)
      (joinColumns := rel.joinColumns)
      (childQuery := childRawQuery)
      (isMany := isMany)
      (extraSelectCols := childExtraCols)
      (limits := limits)
    let path := parentPath ++ [relName]
    let nestedPlans ← planIncludesForTable graph limits (depth + 1) path dstTable.source.name childRawQuery.includes
    plans := plans ++ ({ path, tableName := dstTable.source.name, sql := planned.sql, params := planned.params } :: nestedPlans)
  return plans

/-- A validated, SQL-rendered query plan that can be inspected or printed before execution
(or inspected without executing against a database). -/
public structure QueryPlan (α : Type) where
  private mk ::
  /-- The rendered root PostgreSQL `SELECT` statement and bound `$1, $2, ...` parameters. -/
  rendered : RenderedSql
  /-- Planned child split-query `SELECT` statements for any `include` or nested DTO relations. -/
  includes : List PlannedChildQuery := []
  decodeRows : RowFetcher → Array SqlRow → IO (Array α)

/-- The rendered SQL string for the root query. -/
public def QueryPlan.sql {α : Type} (plan : QueryPlan α) : String :=
  plan.rendered.sql

/-- The bound `$1, $2, ...` parameters for the root query. -/
public def QueryPlan.params {α : Type} (plan : QueryPlan α) : Array SqlValue :=
  plan.rendered.params

/-- All SQL statements in the plan: the root `SELECT` followed by each planned child split-query `SELECT`. -/
public def QueryPlan.allSql {α : Type} (plan : QueryPlan α) : List String :=
  plan.rendered.sql :: plan.includes.map (·.sql)

/-- Format the plan's root SQL, parameters, and any planned split-query `include` SQLs for inspection. -/
public def QueryPlan.format {α : Type} (plan : QueryPlan α) : String := Id.run do
  let mut lines : List String := [
    s!"SQL:\n  {plan.rendered.sql}",
    s!"Params ({plan.rendered.params.size}): {plan.rendered.params.map reprStr |>.toList}"
  ]
  for inc in plan.includes do
    let relPath := String.intercalate "." inc.path
    lines := lines ++ [
      s!"Include [{relPath}] ({inc.tableName}):\n  {inc.sql}",
      s!"  Params ({inc.params.size}): {inc.params.map (fun p => match p with | some v => reprStr v | none => "<parent-key>") |>.toList}"
    ]
  return String.intercalate "\n" lines

public instance {α : Type} : ToString (QueryPlan α) where
  toString := QueryPlan.format

public def QueryPlan.map {α β : Type} (f : α → β) (plan : QueryPlan α) : QueryPlan β := {
  rendered := plan.rendered
  includes := plan.includes
  decodeRows := fun fetcher rows => (·.map f) <$> plan.decodeRows fetcher rows
}

public instance : Functor QueryPlan where
  map := QueryPlan.map

public instance : LawfulFunctor QueryPlan where
  map_const := rfl
  id_map plan := by
    rcases plan with ⟨rendered, includes, decodeRows⟩
    show QueryPlan.map id _ = _
    unfold QueryPlan.map
    congr 1
    funext fetcher rows s
    change EST.bind (decodeRows fetcher rows) (fun a => EST.pure (Array.map id a)) s = decodeRows fetcher rows s
    unfold EST.bind EST.pure
    cases decodeRows fetcher rows s <;> simp
  comp_map g h plan := by
    rcases plan with ⟨rendered, includes, decodeRows⟩
    show QueryPlan.map (h ∘ g) _ = QueryPlan.map h (QueryPlan.map g _)
    unfold QueryPlan.map
    congr 1
    funext fetcher rows s
    change EST.bind (decodeRows fetcher rows) (fun a => EST.pure (Array.map (h ∘ g) a)) s =
      EST.bind (EST.bind (decodeRows fetcher rows) (fun a => EST.pure (Array.map g a))) (fun a => EST.pure (Array.map h a)) s
    unfold EST.bind EST.pure
    cases decodeRows fetcher rows s <;> simp [Array.map_map]

/-- Plan a `Query M` for full `M` row decoding, validating clauses and rendering its SQL without executing it.
Rejects partial `select` or `include`. -/
public def Query.planModels {M : Type} [Queryable M] (q : Query M)
    (limits : QueryLimits := {}) : Except String (QueryPlan M) := do
  if q.raw.select.isSome then
    .error "queryModels does not support partial `select`; use `queryProjections`"
  if !q.raw.includes.isEmpty then
    .error "queryModels does not support `include`; use `queryProjections`"
  let rendered ← q.renderSql (limits := limits)
  return {
    rendered
    decodeRows := fun _ rows =>
      rows.mapM (fun r => liftPlanExcept (@Queryable.decodeRow M _ r))
  }

/-- Plan a `Query M` for dynamic `Queryable.Projection M` decoding (supporting partial `select` and
batched split-query `include`s), validating includes and rendering the root and child SQLs without executing them. -/
public def Query.planProjections {M : Type} [Queryable M] (q : Query M)
    (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    Except String (QueryPlan (Queryable.Projection M)) := do
  let src := Queryable.source M
  let cols := Queryable.columns M
  let extraCols ← collectJoinColsForIncludes src.name graph q.raw.includes
  let rendered ← q.renderSql (extraSelectCols := extraCols) (limits := limits)
  let includes ← planIncludesForTable graph limits 0 [] src.name q.raw.includes
  let requestedSelect := q.raw.select.getD (cols.map (·.name))
  return {
    rendered
    includes
    decodeRows := fun fetcher parentRows => do
      let perRowIncludes ← loadIncludesForRows fetcher graph limits 0 src.name parentRows q.raw.includes
      let mut out : Array (Queryable.Projection M) := #[]
      for i in [:parentRows.size] do
        let proj ← liftPlanExcept <| @Queryable.decodeProjection M _ parentRows[i]! requestedSelect perRowIncludes[i]!
        out := out.push proj
      return out
  }

/-- Plan a `Query M` for static DTO projection (`@[projection_of M]`), validating clauses and
rendering the root and nested relation split-query SQLs without executing them. -/
public def Query.planInto {M : Type} (Dto : Type) [Queryable M] [QueryProjection M Dto]
    (q : Query M) (limits : QueryLimits := {}) : Except String (QueryPlan Dto) := do
  if q.raw.select.isSome then
    .error "queryInto does not support manual `select`; the DTO defines the projected columns"
  let allowedRels := QueryProjection.relationNames M Dto
  for (relName, _) in q.raw.includes do
    if !(allowedRels.contains relName) then
      .error s!"queryInto: include '{relName}' is not a relation field on DTO"
  let effRaw := q.raw.withSelect (some (QueryProjection.selectCols M Dto))
  let rendered ← renderSelect
    (source := Queryable.source M)
    (cols := Queryable.columns M)
    (q := effRaw)
    (extraSelectCols := QueryProjection.extraJoinCols M Dto)
    (limits := limits)
  let includes ← QueryProjection.planIncludes (M := M) (Dto := Dto) limits 0 [] q.raw.includes
  return {
    rendered
    includes
    decodeRows := fun fetcher parentRows =>
      QueryProjection.loadRows (M := M) (Dto := Dto) fetcher limits 0 parentRows q.raw.includes
  }

end AppFrame.Repository.Queryable
