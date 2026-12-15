module

public import AppFrame.Api.Route
public import AppFrame.Api.Router
public import AppFrame.Schema.Registry

namespace AppFrame.SDK

open AppFrame.Api (HttpBinding Route RouteMeta Router)
open AppFrame.Schema (Schema SchemaRegistry SchemaRegistryError)

/-- Errors raised when extracting an `ApiSpec` from routes and routers. -/
public inductive ApiSpecError where
  | schemaConflict (err : SchemaRegistryError)
  | duplicateOperationId
      (operationId : String)
      (firstRoute : String)
      (secondRoute : String)
  | duplicateErrorCode
      (code : String)
      (route : String)
  deriving Repr, BEq

public instance : ToString ApiSpecError where
  toString
    | .schemaConflict err => toString err
    | .duplicateOperationId opId r1 r2 =>
      s!"Duplicate operationId '{opId}' on routes '{r1}' and '{r2}'"
    | .duplicateErrorCode code route =>
      s!"Duplicate error code '{code}' on route '{route}'"

/-- State-erased snapshot of a single `Api.Route` (`operationId`, optional `http?` binding, and metadata). -/
public structure RouteSpec where
  operationId : String
  http? : Option HttpBinding := none
  metadata : RouteMeta := {}
  deriving Repr, BEq, Inhabited

/-- Human-readable label for a `RouteSpec` (HTTP method+path when bound, otherwise `operationId`). -/
public def RouteSpec.label (r : RouteSpec) : String :=
  match r.http? with
  | some h => s!"{h.method} {h.path}"
  | none => r.operationId

/-- Build a `RouteSpec` from an `Api.Route`. -/
public def RouteSpec.ofRoute {SOut SIn : Type} (route : Route SOut SIn) : RouteSpec :=
  { operationId := route.operationId
    http? := route.http?
    metadata := route.metadata }

private def registerRouteMetaSchemas (reg : SchemaRegistry) (m : RouteMeta) :
    Except SchemaRegistryError SchemaRegistry := do
  let reg ← reg.registerAll m.extraSchemas
  let reg ← match m.querySchema with
    | some e => reg.register e
    | none => pure reg
  let reg ← match m.bodySchema with
    | some e => reg.register e
    | none => pure reg
  let reg ← match m.outputSchema with
    | some e => reg.register e
    | none => pure reg
  m.errors.foldlM (fun acc err => acc.register err.schema) reg

/-- Register all named schemas referenced by a single `Route` into `reg`. -/
public def registerRouteSchemas {SOut SIn : Type}
    (reg : SchemaRegistry) (route : Route SOut SIn) :
    Except SchemaRegistryError SchemaRegistry :=
  registerRouteMetaSchemas reg route.metadata

/-- Register all named schemas referenced by all routes in `router` into `reg`. -/
public def registerRouterSchemas {S : Type}
    (reg : SchemaRegistry) (router : Router S) :
    Except SchemaRegistryError SchemaRegistry :=
  router.routes.foldlM registerRouteSchemas reg

/-- State-erased API specification holding deduplicated named schemas and per-route specs
accumulated across one or more routers. -/
public structure ApiSpec where
  registry : SchemaRegistry := {}
  routes : Array RouteSpec := #[]
  deriving Repr, BEq, Inhabited

namespace ApiSpec

/-- An empty `ApiSpec` accumulator. -/
public def empty : ApiSpec := {}

/-- Add a single `RouteSpec`, checking for duplicate `operationId`s, duplicate error codes, and schema name conflicts. -/
public def addRouteSpec (acc : ApiSpec) (spec : RouteSpec) :
    Except ApiSpecError ApiSpec := do
  if let some existing := acc.routes.find? (fun r => r.operationId == spec.operationId) then
    throw (.duplicateOperationId
      (operationId := spec.operationId)
      (firstRoute := existing.label)
      (secondRoute := spec.label))
  let mut seenCodes : Array String := #[]
  for errSpec in spec.metadata.errors do
    for v in errSpec.variants do
      if seenCodes.contains v.code then
        throw (.duplicateErrorCode (code := v.code) (route := spec.label))
      seenCodes := seenCodes.push v.code
  let registry ←
    match registerRouteMetaSchemas acc.registry spec.metadata with
    | .ok r => pure r
    | .error err => throw (.schemaConflict err)
  pure { registry, routes := acc.routes.push spec }

/-- Add a single `Route` (of any state types) to `acc`. -/
public def addRoute {SOut SIn : Type} (acc : ApiSpec) (route : Route SOut SIn) :
    Except ApiSpecError ApiSpec :=
  acc.addRouteSpec (RouteSpec.ofRoute route)

/-- Add all routes from a `Router S` to `acc`. Works across routers with different state types `S`. -/
public def addRouter {S : Type} (acc : ApiSpec) (router : Router S) :
    Except ApiSpecError ApiSpec :=
  router.routes.foldlM addRoute acc

/-- Build an `ApiSpec` from a single `Router S`. -/
public def fromRouter {S : Type} (router : Router S) :
    Except ApiSpecError ApiSpec :=
  empty.addRouter router

/-- Register an additional standalone Lean type `α` (e.g. a shared primitive or error payload) into `acc.registry`. -/
public def registerType (acc : ApiSpec) (α : Type) [Schema α] :
    Except ApiSpecError ApiSpec := do
  match acc.registry.registerType α with
  | .ok registry => pure { acc with registry }
  | .error err => throw (.schemaConflict err)

/-- Merge two `ApiSpec` collections, preserving routes and any manually registered types. -/
public def merge (a b : ApiSpec) : Except ApiSpecError ApiSpec := do
  let acc ← b.routes.foldlM addRouteSpec a
  match acc.registry.merge b.registry with
  | .ok registry => pure { acc with registry }
  | .error err => throw (.schemaConflict err)

end ApiSpec

end AppFrame.SDK
