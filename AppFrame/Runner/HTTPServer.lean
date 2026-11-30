import Lean.Data.Json

namespace HTTPServer

/-- An HTTP header name-value pair. -/
abbrev Header := String × String

/-- Incoming HTTP request passed to a route handler. -/
structure Request where
  method : String
  path : String
  query : String := ""
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- Look up the first header matching `name` (case-insensitive). -/
def Request.header (req : Request) (name : String) : Option String :=
  let target := name.toLower
  req.headers.findSome? fun (k, v) =>
    if k.toLower == target then some v else none

/-- Parse the request body as JSON into `α`. -/
def Request.json [Lean.FromJson α] (req : Request) : Except String α := do
  let json ← Lean.Json.parse req.body
  Lean.fromJson? json

/-- Outgoing HTTP response returned by a route handler. -/
structure Response where
  status : UInt16 := 200
  headers : Array Header := #[]
  body : String := ""
  deriving Repr, Inhabited

/-- Construct a plain-text `Response`. -/
def Response.text (body : String) (status : UInt16 := 200) : Response :=
  { status
    headers := #[("content-type", "text/plain; charset=utf-8")]
    body }

/-- Construct a JSON `Response` from any `ToJson` value. -/
def Response.json [Lean.ToJson α] (payload : α) (status : UInt16 := 200) : Response :=
  { status
    headers := #[("content-type", "application/json")]
    body := (Lean.toJson payload).compress }

/-- Append a header to a `Response`. -/
def Response.withHeader (res : Response) (name value : String) : Response :=
  { res with headers := res.headers.push (name, value) }

/-- Override the status code on a `Response`. -/
def Response.withStatus (res : Response) (status : UInt16) : Response :=
  { res with status }

/-- A route handler producing an HTTP `Response` in `IO`. -/
abbrev Handler := Request → IO Response

/-- A registered HTTP route. -/
structure Route where
  method : String
  path : String
  handler : Handler

/-- An HTTP server configuration holding registered routes. -/
structure Server where
  routes : Array Route := #[]

/-- Create an empty `Server`. -/
def Server.new : Server :=
  { routes := #[] }

/-- Register an endpoint for an explicit HTTP method. -/
def Server.route (server : Server) (method path : String) (handler : Handler) : Server :=
  { routes := server.routes.push { method, path, handler } }

/-- Register a GET endpoint handled by a `Request → IO Response` action. -/
def Server.get (server : Server) (path : String) (handler : Handler) : Server :=
  server.route "GET" path handler

/-- Register a POST endpoint handled by a `Request → IO Response` action. -/
def Server.post (server : Server) (path : String) (handler : Handler) : Server :=
  server.route "POST" path handler

/-- Register a GET endpoint handled by a pure `Request → Response` function. -/
def Server.getPure (server : Server) (path : String) (handler : Request → Response) : Server :=
  server.get path (fun req => pure (handler req))

/-- Register a POST endpoint handled by a pure `Request → Response` function. -/
def Server.postPure (server : Server) (path : String) (handler : Request → Response) : Server :=
  server.post path (fun req => pure (handler req))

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

private def toRawHandler (handler : Handler) : RawHandler := fun rawReq => do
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
def Server.serve (server : Server) (addr : String := "127.0.0.1:3000") : IO Unit :=
  let methods := server.routes.map (·.method)
  let paths := server.routes.map (·.path)
  let handlers := server.routes.map (fun r => toRawHandler r.handler)
  serveRaw addr methods paths handlers

end HTTPServer
