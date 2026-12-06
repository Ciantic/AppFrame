module

public import Lean.Data.Json
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Route

namespace AppFrame.HTTP

/-- Look up the first header matching `name` (case-insensitive). -/
public def Request.header (req : Request) (name : String) : Option String :=
  let target := name.toLower
  req.headers.findSome? fun (k, v) =>
    if k.toLower == target then some v else none

private def hexVal? (c : Char) : Option UInt8 :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat).toUInt8
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10).toUInt8
  else if 'A' ≤ c && c ≤ 'F' then some (c.toNat - 'A'.toNat + 10).toUInt8
  else none

private def urlDecodeAux (acc : ByteArray) : List Char → ByteArray
  | [] => acc
  | '%' :: h1 :: h2 :: tail =>
    match hexVal? h1, hexVal? h2 with
    | some b1, some b2 => urlDecodeAux (acc.push (b1 * 16 + b2)) tail
    | _, _ => urlDecodeAux (acc ++ "%".toUTF8) (h1 :: h2 :: tail)
  | '+' :: tail => urlDecodeAux (acc.push ' '.toNat.toUInt8) tail
  | c :: tail => urlDecodeAux (acc ++ (String.singleton c).toUTF8) tail

private def urlDecode (s : String) : String :=
  let bytes := urlDecodeAux ByteArray.empty s.toList
  String.fromUTF8? bytes |>.getD s

/-- Parse `req.query` (`application/x-www-form-urlencoded`) into key-value pairs. -/
public def Request.queryParams (req : Request) : Array (String × String) :=
  if req.query.isEmpty then
    #[]
  else
    req.query.splitOn "&" |>.foldl (init := #[]) fun acc part =>
      if part.isEmpty then
        acc
      else
        match part.splitOn "=" with
        | [] => acc
        | [k] => acc.push (urlDecode k, "")
        | k :: rest => acc.push (urlDecode k, rest |> "=".intercalate |> urlDecode)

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
