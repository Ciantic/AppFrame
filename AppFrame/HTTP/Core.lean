module

public import AppFrame.State.Core
public import AppFrame.Schema.Core
import AppFrame.FFI.HTTP

namespace AppFrame.HTTP

/-- An HTTP header name-value pair. -/
public abbrev Header := String × String

/-- Incoming HTTP request passed to a handler. -/
public structure Request where
  method : String
  path : String
  query : String := ""
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- Outgoing HTTP response returned by a handler. -/
public structure Response where
  status : UInt16 := 200
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- A single error variant (wire `code` and HTTP `status`) exposed by a route. -/
public structure RouteErrorVariant where
  code : String
  status : UInt16
  deriving Repr, BEq, Inhabited

/-- Schema and status metadata for a typed error (or error group) that a route may return. -/
public structure RouteErrorSpec where
  schema : AppFrame.Schema.SchemaExpr
  variants : Array RouteErrorVariant := #[]
  deriving Repr, BEq, Inhabited

/-- Append `extra` error specs to `existing`, skipping exact duplicates. -/
public def appendUniqueErrors (existing extra : Array RouteErrorSpec) : Array RouteErrorSpec :=
  extra.foldl (fun acc spec =>
    if acc.contains spec then acc else acc.push spec) existing

/-- Typeclass for scoped extraction of a handler parameter `I` from state `S` and `Request`. -/
public class FromRequest (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response
  errors : Array RouteErrorSpec := #[]

public instance {S : Type} : FromRequest S Request where
  withExtracted _ req k := k req

public instance (priority := low) {S I : Type} [AppFrame.State.FromState S I] : FromRequest S I where
  withExtracted s _ k := AppFrame.State.FromState.fromState s |> k

/-- Typeclass for scoped extraction of a request body handler parameter `I`. -/
public class FromRequestBody (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response
  bodySchema? : Option AppFrame.Schema.SchemaExpr := none
  errors : Array RouteErrorSpec := #[]

public instance (priority := default) {S I : Type} [FromRequest S I] : FromRequestBody S I where
  withExtracted := FromRequest.withExtracted
  errors := FromRequest.errors S I

/-- Typeclass for scoped extraction of a query-parameter handler parameter `I`. -/
public class FromRequestQuery (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response
  querySchema? : Option AppFrame.Schema.SchemaExpr := none
  errors : Array RouteErrorSpec := #[]

public instance (priority := default) {S I : Type} [FromRequest S I] : FromRequestQuery S I where
  withExtracted := FromRequest.withExtracted
  errors := FromRequest.errors S I

/-- A request handler producing an HTTP `Response` in `IO`. -/
public abbrev Handler (S : Type) := S → Request → IO Response

/-- A minimal, server-ready HTTP endpoint. -/
public structure Endpoint (S : Type) where
  method : String
  path : String
  handler : Handler S

/-- An HTTP server configuration holding state and registered endpoints. -/
public structure Server (S : Type) where
  state : S
  endpoints : Array (Endpoint S) := #[]

/-- Create an empty `Server` with `Unit` state. -/
public def Server.new : Server Unit :=
  { state := (), endpoints := #[] }

/-- Create an empty `Server` with the given application state. -/
public def Server.withState {S : Type} (state : S) : Server S :=
  { state, endpoints := #[] }

/-- Register an `Endpoint` on `server`. -/
public def Server.addEndpoint {S : Type} (server : Server S) (endpoint : Endpoint S) : Server S :=
  { server with endpoints := server.endpoints.push endpoint }

/-- Register an array of `Endpoint`s on `server`. -/
public def Server.addEndpoints {S : Type} (server : Server S) (endpoints : Array (Endpoint S)) : Server S :=
  { server with endpoints := server.endpoints ++ endpoints }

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
  let methods := server.endpoints.map (·.method)
  let paths := server.endpoints.map (·.path)
  let handlers := server.endpoints.map (fun e => e.handler server.state |> toRawHandler)
  AppFrame.FFI.HTTP.serve addr methods paths handlers

end AppFrame.HTTP
