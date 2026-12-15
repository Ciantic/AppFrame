module

public import Lean.Data.Json
public import AppFrame.Api.Core
public import AppFrame.Api.Route

namespace AppFrame.Api

/-- Look up the first metadata entry matching `name` (case-insensitive). -/
public def Request.meta (req : Request) (name : String) : Option String :=
  let target := name.toLower
  req.metadata.findSome? fun (k, v) =>
    if k.toLower == target then some v else none

/-- Look up the first query parameter matching `name`. -/
public def Request.queryParam (req : Request) (name : String) : Option String :=
  req.query.findSome? fun (k, v) =>
    if k == name then some v else none

/-- Build a JSON object from `req.query` (with string values). -/
public def Request.queryJson (req : Request) : Lean.Json :=
  let fields := req.query.toList.map fun (k, v) => (k, Lean.Json.str v)
  fields |> Lean.Json.mkObj

/-- Decode `req.body` as JSON into `α`. -/
public def Request.json [Lean.FromJson α] (req : Request) : Except String α :=
  match req.body with
  | .json j => Lean.fromJson? j
  | .text s => do
    let j ← Lean.Json.parse s
    Lean.fromJson? j
  | .empty => .error "Empty request body"

/-- Construct a plain-text `Response`. -/
public def Response.text (body : String) (status : UInt16 := 200) : Response :=
  { ok := status < 400
    body := .text body
    http? := some { status } }

/-- Construct a JSON `Response` from any `ToJson` value. -/
public def Response.json [Lean.ToJson α] (payload : α) (status : UInt16 := 200) : Response :=
  { ok := status < 400
    body := .json (Lean.toJson payload)
    http? := some { status } }

public instance : IntoResponse TextMode String where
  intoResponse s := Response.text s |> pure
  outputSchema? := some .string

public instance : IntoResponse TextMode (IO String) where
  intoResponse act := do Response.text (← act) |> pure
  outputSchema? := some .string

public instance {α : Type} [Lean.ToJson α] [AppFrame.Schema.OptSchema α] : IntoResponse JsonMode (IO α) where
  intoResponse act := do Response.json (← act) |> pure
  outputSchema? := AppFrame.Schema.OptSchema.schema? α

public instance (priority := low) {α : Type} [Lean.ToJson α] [AppFrame.Schema.OptSchema α] : IntoResponse JsonMode α where
  intoResponse val := Response.json val |> pure
  outputSchema? := AppFrame.Schema.OptSchema.schema? α

/-- Append an HTTP response header to `res`. -/
public def Response.withHeader (res : Response) (name value : String) : Response :=
  let http := match res.http? with
    | some h => { h with headers := h.headers.push (name, value) }
    | none => { headers := #[(name, value)] }
  { res with http? := some http }

/-- Override the HTTP status code on `res` (and update `ok := status < 400`). -/
public def Response.withStatus (res : Response) (status : UInt16) : Response :=
  let http := match res.http? with
    | some h => { h with status }
    | none => { status }
  { res with ok := status < 400, http? := some http }

end AppFrame.Api
