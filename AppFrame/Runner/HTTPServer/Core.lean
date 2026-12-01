module

public import AppFrame.Runner.State.Core

namespace HTTPServer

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

/-- Typeclass for scoped extraction of a handler parameter `α` from state `S` and `Request`. -/
public class FromRequest (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance {S : Type} : FromRequest S Request where
  withExtracted _ req k := k req

public instance (priority := low) {S α : Type} [State.WithState S α] : FromRequest S α where
  withExtracted s _ k := State.WithState.withState s k

/-- Typeclass for scoped extraction of a request body handler parameter `α` (validated by default). -/
public class FromRequestBody (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromRequestBody S α where
  withExtracted := FromRequest.withExtracted

/-- Typeclass for scoped extraction of a request body handler parameter `α` when `(validate := false)`. -/
public class FromRequestBodyUnvalidated (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromRequestBodyUnvalidated S α where
  withExtracted := FromRequest.withExtracted

/-- Typeclass for scoped extraction of a query-parameter handler parameter `α` (validated by default). -/
public class FromRequestQuery (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromRequestQuery S α where
  withExtracted := FromRequest.withExtracted

/-- Typeclass for scoped extraction of a query-parameter handler parameter `α` when `(validate := false)`. -/
public class FromRequestQueryUnvalidated (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromRequestQueryUnvalidated S α where
  withExtracted := FromRequest.withExtracted

/-- A route handler producing an HTTP `Response` in `IO`. -/
public abbrev Handler (S : Type) := S → Request → IO Response

/-- A registered HTTP route. -/
public structure Route (S : Type) where
  method : String
  path : String
  handler : Handler S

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

-- Flat FFI representations matching `http_server` in Rust (all object fields, no scalar packing).
private structure RawRequest where
  method : String
  path : String
  query : String
  headers : Array String
  body : String

private structure RawResponse where
  status : Nat
  headers : Array String
  body : String

private abbrev RawHandler := RawRequest → IO RawResponse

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

private def toRawHandler (handler : Request → IO Response) : RawHandler := fun rawReq => do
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

@[extern "http_server_serve"]
private opaque serveRaw
  (addr : @& String)
  (methods : @& Array String)
  (paths : @& Array String)
  (handlers : @& Array RawHandler) : IO Unit

/-- Start the Axum HTTP server on `addr` (e.g. `"127.0.0.1:3000"`). -/
public def Server.serve {S : Type} (server : Server S) (addr : String := "127.0.0.1:3000") : IO Unit :=
  let methods := server.routes.map (·.method)
  let paths := server.routes.map (·.path)
  let handlers := server.routes.map (fun r => toRawHandler (r.handler server.state))
  serveRaw addr methods paths handlers

end HTTPServer
