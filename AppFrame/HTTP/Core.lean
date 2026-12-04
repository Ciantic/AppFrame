module

public import AppFrame.State.Core
import AppFrame.FFI.HTTP

namespace AppFrame.HTTP

/-- An HTTP header name-value pair. -/
public abbrev Header := String × String

/-- Incoming HTTP request passed to a route handler. -/
public structure Request where
  method : String
  path : String
  query : String := ""
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- Outgoing HTTP response returned by a route handler. -/
public structure Response where
  status : UInt16 := 200
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- Typeclass for scoped extraction of a handler parameter `I` from state `S` and `Request`. -/
public class FromRequest (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response

public instance {S : Type} : FromRequest S Request where
  withExtracted _ req k := k req

public instance (priority := low) {S I : Type} [AppFrame.State.WithState S I] : FromRequest S I where
  withExtracted s _ k := AppFrame.State.WithState.withState s k

/-- Typeclass for scoped extraction of a request body handler parameter `I`. -/
public class FromRequestBody (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response

public instance (priority := default) {S I : Type} [FromRequest S I] : FromRequestBody S I where
  withExtracted := FromRequest.withExtracted

/-- Typeclass for scoped extraction of a query-parameter handler parameter `I`. -/
public class FromRequestQuery (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response

public instance (priority := default) {S I : Type} [FromRequest S I] : FromRequestQuery S I where
  withExtracted := FromRequest.withExtracted

/-- A route handler producing an HTTP `Response` in `IO`. -/
public abbrev Handler (S : Type) := S → Request → IO Response

/-- A composable middleware adapting a `Handler SIn` into a `Handler SOut`.
Non-enriching middlewares use `Middleware S S`. -/
public abbrev Middleware (SOut : Type) (SIn : Type) := Handler SIn → Handler SOut

/-- Identity middleware that passes state and requests through unchanged. -/
public def Middleware.id {S : Type} : Middleware S S :=
  fun next => next

/-- Compose two middlewares left-to-right: `mw1` runs first (outer), then `mw2` (inner). -/
public def Middleware.andThen {S1 S2 S3 : Type}
    (mw1 : Middleware S1 S2) (mw2 : Middleware S2 S3) : Middleware S1 S3 :=
  fun next => mw1 (mw2 next)

/-- A registered HTTP route. -/
public structure Route (S : Type) where
  method : String
  path : String
  handler : Handler S
  operationId : Option String := none
  batchable : Bool := true
  transactional : Bool := false

/-- Set the `operationId` on a `Route`. -/
public def Route.withOperationId {S : Type} (route : Route S) (operationId : String) : Route S :=
  { route with operationId := some operationId }

/-- Set whether a `Route` can be invoked inside a batch request. -/
public def Route.withBatchable {S : Type} (route : Route S) (batchable : Bool) : Route S :=
  { route with batchable }

/-- Set whether a `Route` can be invoked inside a batch transaction block. -/
public def Route.withTransactional {S : Type} (route : Route S) (transactional : Bool) : Route S :=
  { route with transactional }

/-- Wrap a `Route SIn` with an outer `Middleware SOut SIn`, producing a `Route SOut`. -/
public def Route.withMiddleware {SOut SIn : Type} (route : Route SIn) (mw : Middleware SOut SIn) : Route SOut :=
  { route with handler := mw route.handler }

/-- Wrap a `Route S` with an array of homogeneous middlewares applied outer-to-inner (`mws[0]` runs first). -/
public def Route.withMiddlewares {S : Type} (route : Route S) (mws : Array (Middleware S S)) : Route S :=
  { route with handler := mws.foldr (fun mw next => mw next) route.handler }

/-- A composable group of routes sharing state type `S`. -/
public structure Router (S : Type) where
  routes : Array (Route S) := #[]

/-- An empty `Router S`. -/
public def Router.empty {S : Type} : Router S := {}

/-- An HTTP server configuration holding state and registered routes. -/
public structure Server (S : Type) where
  state : S
  routes : Array (Route S) := #[]

/-- Create an empty `Server` with `Unit` state. -/
public def Server.new : Server Unit :=
  { state := (), routes := #[] }

/-- Create an empty `Server` with the given application state. -/
public def Server.withState {S : Type} (state : S) : Server S :=
  { state, routes := #[] }

/-- Register an endpoint for an explicit HTTP method. -/
public def Server.route {S : Type} (server : Server S) (method path : String) (handler : Handler S) : Server S :=
  { server with routes := server.routes.push { method, path, handler } }

private def pairHeaders (flat : Array String) : Array Header := Id.run do
  let mut out : Array Header := #[]
  let mut i := 0
  while h : i + 1 < flat.size do
    out := out.push (flat[i], flat[i + 1])
    i := i + 2
  return out

private def flattenHeaders (headers : Array Header) : Array String := Id.run do
  let mut out := Array.mkEmpty (headers.size * 2)
  for (k, v) in headers do
    out := out.push k
    out := out.push v
  return out

private def toRawHandler (handler : Request → IO Response) : AppFrame.FFI.HTTP.RawHandler := fun rawReq => do
  let req : Request := {
    method := rawReq.method
    path := rawReq.path
    query := rawReq.query
    headers := pairHeaders rawReq.headers
    body := rawReq.body
  }
  let res ← handler req
  return {
    status := res.status.toNat
    headers := flattenHeaders res.headers
    body := res.body
  }

/-- Start the Axum HTTP server on `addr` (e.g. `"127.0.0.1:3000"`). -/
public def Server.serve {S : Type} (server : Server S) (addr : String := "127.0.0.1:3000") : IO Unit :=
  let methods := server.routes.map (·.method)
  let paths := server.routes.map (·.path)
  let handlers := server.routes.map (fun r => r.handler server.state |> toRawHandler)
  AppFrame.FFI.HTTP.serve addr methods paths handlers

end AppFrame.HTTP
