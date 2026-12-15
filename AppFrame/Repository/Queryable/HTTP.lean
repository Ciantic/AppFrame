module

public import AppFrame.State.Core
public import AppFrame.Validation.Core
public import AppFrame.Schema.Core
public import AppFrame.Repository.Queryable.Schema
public import AppFrame.Repository.Queryable.SDK
public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Queryable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Queryable.HTTP

open AppFrame.Repository.Queryable

/-- Compute the default `operationId` for a `Queryable` model `M` (e.g. `Invoice` → `"queryInvoice"`). -/
public def defaultQueryOperationId (M : Type) [Queryable M] : String :=
  match (Queryable.entityName M).toList with
  | [] => "query"
  | c :: rest => s!"query{String.ofList (c.toUpper :: rest)}"

/-- Decode the `?q=` wire parameter of an incoming `HTTP.Request` into a validated `Query M`. -/
public def decodeRequestQuery (M : Type) [Queryable M] (req : AppFrame.HTTP.Request)
    (graph : QueryGraph) (limits : QueryLimits := {}) : Except String (Query M) := do
  let rawParam := req.queryParam "q" |>.getD ""
  let json ← decodeQueryWireParam rawParam
  Query.fromJson? (M := M) json graph limits

/-- Decode a `Query M` from URL query parameters (`?q=...`), enabling `@[http_query_param]` on
custom `@[http_route]` handlers. -/
public instance {M : Type} [Queryable M] [OptQueryGraph M] : AppFrame.HTTP.FromQuery (Query M) where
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

/-- Build an unauthenticated composable `GET` `HTTP.Route` for a `Queryable` model `M`.
Stage 1 decodes `?q=` into `Validated (Query M)` (returning `400` on invalid queries);
the open `afterValidation` splice point allows post-validation guards (such as tenant/include
authorization) to run before SQL execution; Stage 2 executes `db.queryProjections` and returns
a JSON array of `Queryable.Projection M`.
For authenticated routes, use `queryRoute` (requires `QueryAuthorizer S M`), or
`AppFrame.UserService.Permissions.globalQueryRoute` / `tenantQueryRoute`. -/
public def publicQueryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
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
  let opId := operationId.getD (defaultQueryOperationId M)
  let querySpec := buildQueryRouteSpec M effectiveGraph
  let rootSpec? := querySpec.findEntity? querySpec.rootEntity
  let validateMw :
      AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Route.validateExcept fun _ req =>
      match decodeRequestQuery M req effectiveGraph limits with
      | .ok q => pure (.ok q)
      | .error err => pure (.error (AppFrame.HTTP.Response.badRequestQuery err))
  let handleFn :
      AppFrame.HTTP.Handler (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      let rows ← db.queryProjections w.ctx.val (graph := effectiveGraph) (limits := limits)
      return AppFrame.HTTP.Response.json rows
  { method := "GET"
    path
    middleware := validateMw
    handle := handleFn
    metadata := {
      operationId := some opId
      batchable
      transactional
      querySchema := rootSpec?.map QueryEntitySpec.querySchemaExpr
      outputSchema := rootSpec?.map fun e => AppFrame.Schema.SchemaExpr.array e.projectionSchemaExpr
      extraSchemas := querySpec.allSchemaExprs
      queryRoute := some querySpec
      errors := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidQueryError
    } }

/-- Build an authorized composable `GET` `HTTP.Route` for a `Queryable` model `M`,
dispatching authorization to the `QueryAuthorizer S M` instance for state `S`. -/
public def queryRoute (M : Type) (path : String)
    {S : Type} [Queryable M] [OptQueryGraph M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.Repository.QueryAuthorizer S M]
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let limits : QueryLimits := {
    defaultLimit
    maxLimit
    maxFilterDepth
    maxFilterNodes
    maxIncludeDepth
  }
  let base := publicQueryRoute M path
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
  AppFrame.Repository.withQueryAuthorizer M base (graph? := graph) (limits := limits)

end AppFrame.Repository.Queryable.HTTP
