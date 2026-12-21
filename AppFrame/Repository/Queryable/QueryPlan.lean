module

import all Init.System.ST
public import AppFrame.Dialect
public import AppFrame.Repository.Plan
public import AppFrame.Repository.Queryable.Core
public import AppFrame.Repository.Queryable.Graph
public import AppFrame.Repository.Queryable.Projection

namespace AppFrame.Repository.Queryable

open AppFrame.Sql (PlanError SqlRow SqlValue Target)
open AppFrame.Repository (ChildTemplate RowFetcher Statement)

private def liftPlanExcept {α : Type} : Except String α → IO α
  | .ok v => pure v
  | .error err => throw <| IO.userError err

private def collectJoinColsForIncludes (tableName : String) (graph : QueryGraph)
    (incs : List (String × RawInclude)) : Except PlanError (List String) := do
  let mut cols : List String := []
  for (relName, _) in incs do
    let some rel := graph.findRelation? tableName relName
      | .error (.invalidPlan s!"unknown or non-includable relation '{relName}' on '{tableName}'")
    for (localCol, _) in rel.joinColumns do
      if !(cols.contains localCol) then
        cols := cols ++ [localCol]
  return cols

private partial def loadIncludesForRows (fetcher : RowFetcher) (childPlanner : ChildPlanner)
    (graph : QueryGraph) (limits : QueryLimits) (depth : Nat) (parentSourceName : String)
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
    let childExtraCols ← liftPlanError <| collectJoinColsForIncludes dstTable.source.name graph childRawQuery.includes
    let (rowKeys, childRows) ← fetchChildBatch
      (fetcher := fetcher)
      (childPlanner := childPlanner)
      (limits := limits)
      (path := [relName])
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
      let childNestedIncludes ← loadIncludesForRows fetcher childPlanner graph limits (depth + 1)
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

private partial def planIncludesForTable (childPlanner : ChildPlanner) (graph : QueryGraph)
    (limits : QueryLimits) (depth : Nat) (parentPath : List String) (parentTableName : String)
    (incs : List (String × RawInclude)) : Except PlanError (List ChildTemplate) := do
  if incs.isEmpty then
    return []
  if depth >= limits.maxIncludeDepth then
    .error (.invalidPlan s!"include nesting exceeds maxIncludeDepth ({limits.maxIncludeDepth})")
  let mut plans : List ChildTemplate := []
  for (relName, incNode) in incs do
    let some rel := graph.findRelation? parentTableName relName
      | .error (.invalidPlan s!"unknown or non-includable relation '{relName}' on '{parentTableName}'")
    let some dstTable := graph.findTable? rel.dstTable
      | .error (.invalidPlan s!"target table '{rel.dstTable}' for relation '{relName}' is not registered in QueryGraph")
    let (childRawQuery, isMany) := match incNode with
      | .ref sel nested => (RawQuery.mk sel nested [] [] none none, false)
      | .many cq => (cq, true)
    let childExtraCols ← collectJoinColsForIncludes dstTable.source.name graph childRawQuery.includes
    let path := parentPath ++ [relName]
    let tmpl ← childPlanner path dstTable.source dstTable.columns rel.joinColumns
      childRawQuery isMany childExtraCols limits
    let nestedPlans ← planIncludesForTable childPlanner graph limits (depth + 1) path
      dstTable.source.name childRawQuery.includes
    plans := plans ++ (tmpl :: nestedPlans)
  return plans

/-- A validated, target-tagged query plan that can be inspected without executing against a database. -/
public structure QueryPlan (α : Type) where
  private mk ::
  /-- Target backend and bind budget this plan was compiled for. -/
  target : Target
  /-- The compiled root `SELECT` statement. -/
  root : Statement
  /-- Compiled child split-query templates for any `include` or nested DTO relations. -/
  includes : List ChildTemplate := []
  decodeRows : RowFetcher → Array SqlRow → IO (Array α)

/-- The rendered SQL string for the root query. -/
public def QueryPlan.sql {α : Type} (plan : QueryPlan α) : String :=
  plan.root.sql

/-- The constant bound parameters for the root query. -/
public def QueryPlan.params {α : Type} (plan : QueryPlan α) : Array SqlValue :=
  plan.root.constParams

/-- All SQL strings in the plan: the root `SELECT` followed by each child template SQL. -/
public def QueryPlan.allSql {α : Type} (plan : QueryPlan α) : List String :=
  plan.root.sql :: plan.includes.map (·.sqlTemplate)

/-- Format the plan's target, root SQL, parameters, and any child templates for inspection. -/
public def QueryPlan.format {α : Type} (plan : QueryPlan α) : String := Id.run do
  let mut lines : List String := [
    s!"Target: {plan.target}",
    plan.root.format
  ]
  for inc in plan.includes do
    let relPath := String.intercalate "." inc.path
    lines := lines ++ [
      s!"Include [{relPath}] ({inc.tableName}):\n  {inc.sqlTemplate}",
      s!"  Params ({inc.previewParams.size}): {inc.previewParams.map (fun p => match p with | some v => reprStr v | none => "<parent-key>") |>.toList}"
    ]
  return String.intercalate "\n" lines

public instance {α : Type} : ToString (QueryPlan α) where
  toString := QueryPlan.format

public def QueryPlan.map {α β : Type} (f : α → β) (plan : QueryPlan α) : QueryPlan β := {
  target := plan.target
  root := plan.root
  includes := plan.includes
  decodeRows := fun fetcher rows => (·.map f) <$> plan.decodeRows fetcher rows
}

public instance : Functor QueryPlan where
  map := QueryPlan.map

public instance : LawfulFunctor QueryPlan where
  map_const := rfl
  id_map plan := by
    rcases plan with ⟨target, root, includes, decodeRows⟩
    show QueryPlan.map id _ = _
    unfold QueryPlan.map
    congr 1
    funext fetcher rows s
    change EST.bind (decodeRows fetcher rows) (fun a => EST.pure (Array.map id a)) s = decodeRows fetcher rows s
    unfold EST.bind EST.pure
    cases decodeRows fetcher rows s <;> simp
  comp_map g h plan := by
    rcases plan with ⟨target, root, includes, decodeRows⟩
    show QueryPlan.map (h ∘ g) _ = QueryPlan.map h (QueryPlan.map g _)
    unfold QueryPlan.map
    congr 1
    funext fetcher rows s
    change EST.bind (decodeRows fetcher rows) (fun a => EST.pure (Array.map (h ∘ g) a)) s =
      EST.bind (EST.bind (decodeRows fetcher rows) (fun a => EST.pure (Array.map g a))) (fun a => EST.pure (Array.map h a)) s
    unfold EST.bind EST.pure
    cases decodeRows fetcher rows s <;> simp [Array.map_map]

/-- Plan a `Query M` for full `M` row decoding using the supplied backend `Dialect`. -/
public def Query.planModels {b : AppFrame.Sql.Backend} {M : Type} [Queryable b M] (q : Query M)
    (target : AppFrame.Sql.Dialect b)
    (limits : QueryLimits := {}) : Except PlanError (QueryPlan M) := do
  if q.raw.select.isSome then
    .error (.invalidPlan "queryModels does not support partial `select`; use `queryProjections`")
  if !q.raw.includes.isEmpty then
    .error (.invalidPlan "queryModels does not support `include`; use `queryProjections`")
  let root ← target.selectPlanner (Queryable.source b M) (Queryable.columns b M) q.raw [] limits
  return {
    target := target.toTarget
    root
    decodeRows := fun _ rows =>
      rows.mapM (fun r => liftPlanExcept (@Queryable.decodeRow b M _ r))
  }

/-- Plan a `Query M` for dynamic `QueryableMeta.Projection M` decoding using the supplied backend planners. -/
public def Query.planProjections {b : AppFrame.Sql.Backend} {M : Type} [Queryable b M] (q : Query M)
    (target : AppFrame.Sql.Dialect b)
    (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) :
    Except PlanError (QueryPlan (QueryableMeta.Projection M)) := do
  let childPlanner := target.childPlanner target.toTarget
  let src := Queryable.source b M
  let cols := Queryable.columns b M
  let extraCols ← collectJoinColsForIncludes src.name graph q.raw.includes
  let root ← target.selectPlanner src cols q.raw extraCols limits
  let includes ← planIncludesForTable childPlanner graph limits 0 [] src.name q.raw.includes
  let requestedSelect := q.raw.select.getD (cols.map (·.name))
  return {
    target := target.toTarget
    root
    includes
    decodeRows := fun fetcher parentRows => do
      let perRowIncludes ← loadIncludesForRows fetcher childPlanner graph limits 0 src.name parentRows q.raw.includes
      let mut out : Array (QueryableMeta.Projection M) := #[]
      for i in [:parentRows.size] do
        let proj ← liftPlanExcept <| @Queryable.decodeProjection b M _ parentRows[i]! requestedSelect perRowIncludes[i]!
        out := out.push proj
      return out
  }

/-- Plan a `Query M` for static DTO projection (`@[projection_of M]`) using the supplied backend planners. -/
public def Query.planInto {b : AppFrame.Sql.Backend} {M : Type} (Dto : Type) [Queryable b M] [QueryProjection b M Dto]
    (q : Query M) (target : AppFrame.Sql.Dialect b)
    (limits : QueryLimits := {}) : Except PlanError (QueryPlan Dto) := do
  if q.raw.select.isSome then
    .error (.invalidPlan "queryInto does not support manual `select`; the DTO defines the projected columns")
  let childPlanner := target.childPlanner target.toTarget
  let allowedRels := QueryProjection.relationNames b M Dto
  for (relName, _) in q.raw.includes do
    if !(allowedRels.contains relName) then
      .error (.invalidPlan s!"queryInto: include '{relName}' is not a relation field on DTO")
  let effRaw := q.raw.withSelect (some (QueryProjection.selectCols b M Dto))
  let root ← target.selectPlanner (Queryable.source b M) (Queryable.columns b M) effRaw
    (QueryProjection.extraJoinCols b M Dto) limits
  let includes ← QueryProjection.planIncludes (b := b) (M := M) (Dto := Dto) childPlanner limits 0 [] q.raw.includes
  return {
    target := target.toTarget
    root
    includes
    decodeRows := fun fetcher parentRows =>
      QueryProjection.loadRows (b := b) (M := M) (Dto := Dto) fetcher childPlanner limits 0 parentRows q.raw.includes
  }

end AppFrame.Repository.Queryable
