module

public import Lean.Data.Json
public import AppFrame.Api.Query
public import AppFrame.HTTP.Core

namespace AppFrame.HTTP

/-- Look up the first header matching `name` (case-insensitive). -/
public def Request.header (req : Request) (name : String) : Option String :=
  let target := name.toLower
  req.headers.findSome? fun (k, v) =>
    if k.toLower == target then some v else none

/-- Parse `req.query` (`application/x-www-form-urlencoded`) into key-value pairs. -/
public def Request.queryParams (req : Request) : Array (String × String) :=
  AppFrame.Api.parseQueryString req.query

/-- Look up the first query parameter matching `name`. -/
public def Request.queryParam (req : Request) (name : String) : Option String :=
  req.queryParams.findSome? fun (k, v) =>
    if k == name then some v else none

/-- Build a JSON object from `req.queryParams` (with string values). -/
public def Request.queryJson (req : Request) : Lean.Json :=
  let fields := req.queryParams.toList.map fun (k, v) => (k, Lean.Json.str v)
  fields |> Lean.Json.mkObj

/-- Parse the request body as JSON into `α`. -/
public def Request.json [Lean.FromJson α] (req : Request) : Except String α := do
  let json ← Lean.Json.parse req.body
  Lean.fromJson? json

/-- Construct a plain-text `Response`. -/
public def Response.text (body : String) (status : UInt16 := 200) : Response :=
  { status
    headers := #[("content-type", "text/plain; charset=utf-8")]
    body }

/-- Construct a JSON `Response` from any `ToJson` value. -/
public def Response.json [Lean.ToJson α] (payload : α) (status : UInt16 := 200) : Response :=
  { status
    headers := #[("content-type", "application/json")]
    body := payload |> Lean.toJson |>.compress }

/-- Append a header to a `Response`. -/
public def Response.withHeader (res : Response) (name value : String) : Response :=
  { res with headers := res.headers.push (name, value) }

/-- Override the status code on a `Response`. -/
public def Response.withStatus (res : Response) (status : UInt16) : Response :=
  { res with status }

/-- Construct a GET `Endpoint` handled by a `Handler S` action. -/
public def Endpoint.get {S : Type} (path : String) (handler : Handler S) : Endpoint S :=
  { method := "GET", path, handler }

/-- Construct a POST `Endpoint` handled by a `Handler S` action. -/
public def Endpoint.post {S : Type} (path : String) (handler : Handler S) : Endpoint S :=
  { method := "POST", path, handler }

/-- Construct a GET `Endpoint` handled by a pure `Request → Response` function. -/
public def Endpoint.getPure {S : Type} (path : String) (handler : Request → Response) : Endpoint S :=
  Endpoint.get path (fun _ req => pure (handler req))

/-- Construct a POST `Endpoint` handled by a pure `Request → Response` function. -/
public def Endpoint.postPure {S : Type} (path : String) (handler : Request → Response) : Endpoint S :=
  Endpoint.post path (fun _ req => pure (handler req))

end AppFrame.HTTP
