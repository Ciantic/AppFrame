module

public import AppFrame.HTTP.Route
public import AppFrame.HTTP.Router
public import AppFrame.Schema.Registry
public import AppFrame.SDK.Zod

namespace AppFrame.SDK

open AppFrame.HTTP (Route RouteMeta Router)
open AppFrame.Schema (Schema SchemaRegistry SchemaRegistryError)

/-- Errors raised when extracting an `ApiSpec` from routes and routers. -/
public inductive ApiSpecError where
  | schemaConflict (err : SchemaRegistryError)
  | duplicateOperationId
      (operationId : String)
      (firstMethod : String)
      (firstPath : String)
      (secondMethod : String)
      (secondPath : String)
  | duplicateErrorCode
      (code : String)
      (method : String)
      (path : String)
  deriving Repr, BEq

public instance : ToString ApiSpecError where
  toString
    | .schemaConflict err => toString err
    | .duplicateOperationId opId m1 p1 m2 p2 =>
      s!"Duplicate operationId '{opId}' on routes '{m1} {p1}' and '{m2} {p2}'"
    | .duplicateErrorCode code method path =>
      s!"Duplicate error code '{code}' on route '{method} {path}'"

/-- State-erased snapshot of a single HTTP route (method, path, and metadata). -/
public structure RouteSpec where
  method : String
  path : String
  metadata : RouteMeta := {}
  deriving Repr, BEq, Inhabited

/-- Build a `RouteSpec` from a `Route`. -/
public def RouteSpec.ofRoute {SOut SIn : Type} (route : Route SOut SIn) : RouteSpec :=
  { method := route.method
    path := route.path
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
  if let some opId := spec.metadata.operationId then
    if let some existing := acc.routes.find? (fun r => r.metadata.operationId == some opId) then
      throw (.duplicateOperationId
        (operationId := opId)
        (firstMethod := existing.method)
        (firstPath := existing.path)
        (secondMethod := spec.method)
        (secondPath := spec.path))
  let mut seenCodes : Array String := #[]
  for errSpec in spec.metadata.errors do
    for v in errSpec.variants do
      if seenCodes.contains v.code then
        throw (.duplicateErrorCode (code := v.code) (method := spec.method) (path := spec.path))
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

/-- Emit all registered named schemas as a TypeScript Zod v4 module string. -/
public def emitZodTs (acc : ApiSpec) (opts : Zod.EmitOptions := {}) : String :=
  Zod.emitModule (opts := opts) acc.registry

end ApiSpec

/-- Extract an `ApiSpec` from `router` and emit its schemas as a TypeScript Zod v4 module string. -/
public def emitZodTs {S : Type} (router : Router S)
    (opts : Zod.EmitOptions := {}) : Except ApiSpecError String :=
  ApiSpec.fromRouter router |>.map (·.emitZodTs (opts := opts))

end AppFrame.SDK
