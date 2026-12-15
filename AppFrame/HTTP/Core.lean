module

import AppFrame.FFI.HTTP

namespace AppFrame.HTTP

/-- An HTTP header name-value pair. -/
public abbrev Header := String × String

/-- Incoming HTTP wire request passed to an HTTP `Handler`. -/
public structure Request where
  method : String
  path : String
  query : String := ""
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- Outgoing HTTP wire response returned by an HTTP `Handler`. -/
public structure Response where
  status : UInt16 := 200
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- A low-level HTTP request handler producing an HTTP `Response` in `IO`. -/
public abbrev Handler (S : Type) := S → Request → IO Response

/-- A minimal, server-ready HTTP endpoint. -/
public structure Endpoint (S : Type) where
  method : String
  path : String
  handler : Handler S
  deriving Inhabited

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

/-- Start the HTTP server on `addr` (e.g. `"127.0.0.1:3000"`). -/
public def Server.serve {S : Type} (server : Server S) (addr : String := "127.0.0.1:3000") : IO Unit :=
  let methods := server.endpoints.map (·.method)
  let paths := server.endpoints.map (·.path)
  let handlers := server.endpoints.map (fun e => e.handler server.state |> toRawHandler)
  AppFrame.FFI.HTTP.serve addr methods paths handlers

end AppFrame.HTTP
