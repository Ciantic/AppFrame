import Lean.Data.Json
import AppFrame.Runner.HTTPServer.Core

namespace HTTPServer

/-- Look up the first header matching `name` (case-insensitive). -/
def Request.header (req : Request) (name : String) : Option String :=
  let target := name.toLower
  req.headers.findSome? fun (k, v) =>
    if k.toLower == target then some v else none

/-- Parse the request body as JSON into `α`. -/
def Request.json [Lean.FromJson α] (req : Request) : Except String α := do
  let json ← Lean.Json.parse req.body
  Lean.fromJson? json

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

/-- Register a pre-built `Route`. -/
def Server.addRoute (server : Server) (route : Route) : Server :=
  { routes := server.routes.push route }

/-- Register an array of pre-built `Route`s. -/
def Server.addRoutes (server : Server) (routes : Array Route) : Server :=
  { routes := server.routes ++ routes }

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

end HTTPServer
