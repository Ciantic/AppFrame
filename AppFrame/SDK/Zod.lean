module

public import AppFrame.HTTP.Route
public import AppFrame.HTTP.Router
public import AppFrame.Zod.Registry
public import AppFrame.Zod.Emit

namespace AppFrame.SDK

open AppFrame.HTTP (Route RouteMeta Router)

/-- Errors raised when extracting Zod schemas from routes and routers. -/
public inductive RouterSchemaError where
  | schemaConflict (err : AppFrame.Zod.SchemaRegistryError)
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

public instance : ToString RouterSchemaError where
  toString
    | .schemaConflict err => toString err
    | .duplicateOperationId opId m1 p1 m2 p2 =>
      s!"Duplicate operationId '{opId}' on routes '{m1} {p1}' and '{m2} {p2}'"
    | .duplicateErrorCode code method path =>
      s!"Duplicate error code '{code}' on route '{method} {path}'"

/-- State-erased schema and metadata snapshot of a single HTTP route. -/
public structure RouteSchemaSpec where
  method : String
  path : String
  metadata : RouteMeta := {}
  deriving Repr, BEq, Inhabited

/-- Build a `RouteSchemaSpec` from a `Route`. -/
public def RouteSchemaSpec.ofRoute {SOut SIn : Type} (route : Route SOut SIn) : RouteSchemaSpec :=
  { method := route.method
    path := route.path
    metadata := route.metadata }

private def registerRouteMetaSchemas (reg : AppFrame.Zod.SchemaRegistry) (m : RouteMeta) :
    Except AppFrame.Zod.SchemaRegistryError AppFrame.Zod.SchemaRegistry := do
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

/-- Register all named Zod schemas referenced by a single `Route` into `reg`. -/
public def _root_.AppFrame.Zod.SchemaRegistry.addRoute {SOut SIn : Type}
    (reg : AppFrame.Zod.SchemaRegistry) (route : Route SOut SIn) :
    Except AppFrame.Zod.SchemaRegistryError AppFrame.Zod.SchemaRegistry :=
  registerRouteMetaSchemas reg route.metadata

/-- Register all named Zod schemas referenced by all routes in `router` into `reg`. -/
public def _root_.AppFrame.Zod.SchemaRegistry.addRouter {S : Type}
    (reg : AppFrame.Zod.SchemaRegistry) (router : Router S) :
    Except AppFrame.Zod.SchemaRegistryError AppFrame.Zod.SchemaRegistry :=
  router.routes.foldlM (fun acc r => acc.addRoute r) reg

/-- State-erased collection of deduplicated named Zod schemas and per-route specs across one or more routers. -/
public structure RouterSchemas where
  registry : AppFrame.Zod.SchemaRegistry := {}
  routes : Array RouteSchemaSpec := #[]
  deriving Repr, BEq, Inhabited

namespace RouterSchemas

/-- An empty `RouterSchemas` accumulator. -/
public def empty : RouterSchemas := {}

/-- Add a single `RouteSchemaSpec`, checking for duplicate `operationId`s, duplicate error codes, and schema name conflicts. -/
public def addRouteSpec (acc : RouterSchemas) (spec : RouteSchemaSpec) :
    Except RouterSchemaError RouterSchemas := do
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
public def addRoute {SOut SIn : Type} (acc : RouterSchemas) (route : Route SOut SIn) :
    Except RouterSchemaError RouterSchemas :=
  acc.addRouteSpec (RouteSchemaSpec.ofRoute route)

/-- Add all routes from a `Router S` to `acc`. Works across routers with different state types `S`. -/
public def addRouter {S : Type} (acc : RouterSchemas) (router : Router S) :
    Except RouterSchemaError RouterSchemas :=
  router.routes.foldlM addRoute acc

/-- Register an additional standalone Lean type `α` (e.g. a shared primitive or error payload) into `acc.registry`. -/
public def registerType (acc : RouterSchemas) (α : Type) [AppFrame.Zod.ZodSchema α] :
    Except RouterSchemaError RouterSchemas := do
  match acc.registry.registerType α with
  | .ok registry => pure { acc with registry }
  | .error err => throw (.schemaConflict err)

/-- Merge two `RouterSchemas` collections, preserving routes and any manually registered types. -/
public def merge (a b : RouterSchemas) : Except RouterSchemaError RouterSchemas := do
  let acc ← b.routes.foldlM addRouteSpec a
  match acc.registry.merge b.registry with
  | .ok registry => pure { acc with registry }
  | .error err => throw (.schemaConflict err)

/-- Emit all registered named Zod schemas as a TypeScript module string. -/
public def emitZodTs (acc : RouterSchemas) (opts : AppFrame.Zod.EmitOptions := {}) : String :=
  acc.registry.emitTs (opts := opts)

end RouterSchemas

/-- Collect all named Zod schemas from `router` into a deduplicated, dependency-ordered `SchemaRegistry`. -/
public def collectZodRegistry {S : Type} (router : Router S) :
    Except AppFrame.Zod.SchemaRegistryError AppFrame.Zod.SchemaRegistry :=
  AppFrame.Zod.SchemaRegistry.empty.addRouter router

/-- Extract both the `SchemaRegistry` and per-route `RouteSchemaSpec`s from `router`. -/
public def extractZodSchemas {S : Type} (router : Router S) :
    Except RouterSchemaError RouterSchemas :=
  RouterSchemas.empty.addRouter router

/-- Extract schemas from `router` and emit them as a TypeScript Zod v4 module string. -/
public def emitZodTs {S : Type} (router : Router S)
    (opts : AppFrame.Zod.EmitOptions := {}) : Except RouterSchemaError String :=
  extractZodSchemas router |>.map (·.emitZodTs (opts := opts))

end AppFrame.SDK
