module

public import AppFrame.State.Core
public import AppFrame.Validation.Core
public import AppFrame.Schema.Core
public import AppFrame.Sql.Target
public import AppFrame.Planning
public import AppFrame.Repository.Queryable.Schema
public import AppFrame.Repository.Queryable.SDK
public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Queryable.Db
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.Database

namespace AppFrame.Repository.Queryable.Api

open AppFrame.Sql (PlanError Dialect)
open AppFrame.Repository.Queryable

/-- Typed runtime API errors raised by query routes alongside `InvalidQueryError`. -/
@[api_error databaseBusy 503 "Database is temporarily busy. Please retry later.",
  api_error internalError 500 "Internal server error."]
public inductive QueryRuntimeApiError where
  | databaseBusy
  | internalError
  deriving Repr, BEq, AppFrame.Api.ApiError

private def queryRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidQueryError
  let e2 := AppFrame.Api.ApiError.errorSpecs QueryRuntimeApiError
  AppFrame.Api.appendUniqueErrors e1 e2

/-- Compute the default `operationId` for a `Queryable` model `M` (e.g. `Invoice` → `"queryInvoice"`). -/
public def defaultQueryOperationId (M : Type) [Queryable M] : String :=
  match (Queryable.entityName M).toList with
  | [] => "query"
  | c :: rest => s!"query{String.ofList (c.toUpper :: rest)}"

/-- Decode the `?q=` wire parameter of an incoming `Api.Request` into a validated `Query M`. -/
public def decodeRequestQuery (M : Type) [Queryable M] (req : AppFrame.Api.Request)
    (graph : QueryGraph) (limits : QueryLimits := {}) : Except String (Query M) := do
  let rawParam := req.queryParam "q" |>.getD ""
  let json ← decodeQueryWireParam rawParam
  Query.fromJson? (M := M) json graph limits

/-- Decode a `Query M` from query parameters (`q=...`), enabling `@[query_param]` on
custom `@[api_route]` / `@[http_route]` handlers. -/
public instance {M : Type} [Queryable M] [OptQueryGraph M] : AppFrame.Api.FromQuery (Query M) where
  fromQuery params := do
    let rawParam :=
      params.findSome? (fun (k, v) => if k == "q" then some v else none) |>.getD ""
    let json ← decodeQueryWireParam rawParam
    Query.fromJson? (M := M) json (OptQueryGraph.graph M)

/-- `Query M` is validated during `Query.fromJson?` decoding. -/
public instance {M : Type} : AppFrame.Validation.Validatable (Query M) where
  validate := pure

private def toQueryRelationCardinality : AppFrame.Relations.Cardinality → QueryRelationCardinality
  | .one => .one
  | .optionalOne => .optionalOne
  | .many => .many

private def graphTableToEntitySpec (graph : QueryGraph) (gt : GraphTable) : QueryEntitySpec :=
  let fields := gt.columns.toArray.map fun c =>
    { name := c.name
      scalarSchema := c.scalarSchema
      elemSchema := c.elemSchema
      nullable := c.nullable
      orderable := c.orderable
      allowedOps := c.allowedOps.toArray.map QueryOp.toWireName }
  let relations := (graph.relationsFrom gt.source.name).toArray.filterMap fun r =>
    (graph.findTable? r.dstTable).map fun dst =>
      { name := r.name
        targetEntity := dst.entityName
        cardinality := toQueryRelationCardinality r.cardinality }
  { entityName := gt.entityName, fields, relations }

/-- Build a target-neutral `QueryRouteSpec` for root model `M` and its reachable `include` graph. -/
public def buildQueryRouteSpec (M : Type) [Queryable M] (graph : QueryGraph) :
    QueryRouteSpec := Id.run do
  let rootTableName := (Queryable.source M).name
  let rootEntity := Queryable.entityName M
  let effectiveGraph := graph.addModel M
  let mut queue : List String := [rootTableName]
  let mut visited : Array String := #[]
  let mut entities : Array QueryEntitySpec := #[]
  while !queue.isEmpty do
    match queue with
    | [] => break
    | tbl :: rest =>
      queue := rest
      if visited.contains tbl then
        continue
      visited := visited.push tbl
      if let some gt := effectiveGraph.findTable? tbl then
        entities := entities.push (graphTableToEntitySpec effectiveGraph gt)
        for rel in effectiveGraph.relationsFrom tbl do
          if !visited.contains rel.dstTable then
            queue := queue ++ [rel.dstTable]
  return { rootEntity, entities }

/-- Validate `M` and every reachable `include` target in `graph` against the selected database. -/
public def validateQueryGraphForTarget {S : Type} (M : Type) [Queryable M] (graph : QueryGraph)
    (database : RouteDatabase S) : Except PlanError Unit := do
  let rootTableName := (Queryable.source M).name
  let effectiveGraph := graph.addModel M
  let mut queue : List String := [rootTableName]
  let mut visited : Array String := #[]
  while !queue.isEmpty do
    match queue with
    | [] => break
    | tbl :: rest =>
      queue := rest
      if visited.contains tbl then
        continue
      visited := visited.push tbl
      if let some gt := effectiveGraph.findTable? tbl then
        match gt.source with
        | .table table _ => database.checkTable table
        | .subquery name _ _ => database.checkSubquery name
        AppFrame.Planning.validateQuerySource database.target gt.source gt.columns
        for rel in effectiveGraph.relationsFrom tbl do
          if !visited.contains rel.dstTable then
            queue := queue ++ [rel.dstTable]
  return ()

/-- Build an unauthenticated composable `Api.Route` (`GET`) for a `Queryable` model `M` on the selected database.
Validates `M` and its entire reachable `include` graph against the selected database at construction time. -/
public def publicQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (defaultLimit : Nat := 50)
    (maxLimit : Nat := 200)
    (maxFilterDepth : Nat := 16)
    (maxFilterNodes : Nat := 128)
    (maxIncludeDepth : Nat := 3)
    (graph : Option QueryGraph := none)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hLimits : 1 ≤ defaultLimit ∧ defaultLimit ≤ maxLimit := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S)) := do
  let _ := hPath
  let _ := hLimits
  let limits : QueryLimits := {
    defaultLimit
    maxLimit
    maxFilterDepth
    maxFilterNodes
    maxIncludeDepth
  }
  let effectiveGraph := graph.getD (OptQueryGraph.graph M)
  validateQueryGraphForTarget M effectiveGraph database
  let opId := operationId.getD (defaultQueryOperationId M)
  let querySpec := buildQueryRouteSpec M effectiveGraph
  let rootSpec? := querySpec.findEntity? querySpec.rootEntity
  let validateMw :
      AppFrame.Api.Middleware S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
    AppFrame.Api.Route.validateExcept fun _ req =>
      match decodeRequestQuery M req effectiveGraph limits with
      | .ok q => pure (.ok q)
      | .error err => pure (.error (AppFrame.Api.Response.badRequestQuery err))
  let handleFn :
      AppFrame.Api.Handler (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S) :=
    fun w _req => do
      let db : AppFrame.Db := database.get w.inner
      if db.target.backend != database.target.backend then
        return AppFrame.Api.ApiError.toResponse QueryRuntimeApiError.internalError
      match w.ctx.val.planProjections (target := db.target) (graph := effectiveGraph) (limits := limits) with
      | .error (.bindBudgetExceeded _ _ _) =>
        return AppFrame.Api.Response.badRequestQuery "Query exceeds maximum filter parameter limit."
      | .error (.invalidPlan msg) =>
        return AppFrame.Api.Response.badRequestQuery msg
      | .error _ =>
        return AppFrame.Api.ApiError.toResponse QueryRuntimeApiError.internalError
      | .ok plan =>
        try
          let rows ← db.executePlan plan
          return AppFrame.Api.Response.json rows
        catch _ =>
          return AppFrame.Api.ApiError.toResponse QueryRuntimeApiError.internalError
  return {
    operationId := opId
    http? := some { method := "GET", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      databaseKeys := [database.key]
      querySchema := rootSpec?.map QueryEntitySpec.querySchemaExpr
      outputSchema := rootSpec?.map fun e => AppFrame.Schema.SchemaExpr.array e.projectionSchemaExpr
      extraSchemas := querySpec.allSchemaExprs
      queryRoute := some querySpec
      errors := queryRouteErrors
    }
  }

/-- Build an authorized composable `Api.Route` (`GET`) for a `Queryable` model `M` on the selected database,
dispatching authorization to the `QueryAuthorizer S M` instance for state `S`. -/
public def queryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [AppFrame.Repository.QueryAuthorizer S M]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (defaultLimit : Nat := 50)
    (maxLimit : Nat := 200)
    (maxFilterDepth : Nat := 16)
    (maxFilterNodes : Nat := 128)
    (maxIncludeDepth : Nat := 3)
    (graph : Option QueryGraph := none)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hLimits : 1 ≤ defaultLimit ∧ defaultLimit ≤ maxLimit := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query M)) S)) := do
  let limits : QueryLimits := {
    defaultLimit
    maxLimit
    maxFilterDepth
    maxFilterNodes
    maxIncludeDepth
  }
  let base ← publicQueryRoute M path
    (database := database)
    (operationId := operationId)
    (defaultLimit := defaultLimit)
    (maxLimit := maxLimit)
    (maxFilterDepth := maxFilterDepth)
    (maxFilterNodes := maxFilterNodes)
    (maxIncludeDepth := maxIncludeDepth)
    (graph := graph)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hLimits := hLimits)
  return AppFrame.Repository.withQueryAuthorizer M base (graph? := graph) (limits := limits)

end AppFrame.Repository.Queryable.Api
