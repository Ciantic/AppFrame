module

public import Lean.Data.Json
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.RouteExt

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

public instance : IntoResponse TextMode (IO String) where
  intoResponse act := do Response.text (← act) |> pure

public instance {α : Type} [Lean.ToJson α] : IntoResponse JsonMode (IO α) where
  intoResponse act := do Response.json (← act) |> pure

public instance (priority := low) {α : Type} [Lean.ToJson α] : IntoResponse JsonMode α where
  intoResponse val := Response.json val |> pure

/-- Append a header to a `Response`. -/
public def Response.withHeader (res : Response) (name value : String) : Response :=
  { res with headers := res.headers.push (name, value) }

/-- Override the status code on a `Response`. -/
public def Response.withStatus (res : Response) (status : UInt16) : Response :=
  { res with status }

/-- Lift a short-circuiting pre-handler guard into a `Middleware S S`. -/
public def Middleware.guard {S : Type} (g : S → Request → IO (Option Response)) : Middleware S S :=
  fun next state req => do
    if let some res ← g state req then
      return res
    next state req

/-- Register a pre-built `Route` on a `Router`. -/
public def Router.addRoute {S : Type} (router : Router S) (route : Route S) : Router S :=
  { router with routes := router.routes.push route }

/-- Register a pre-built `RouteExt` on a `Router` by erasing it to a `Route`. -/
public def Router.addRouteExt {SOut SIn I : Type} (router : Router SOut) (route : RouteExt SOut SIn I) : Router SOut :=
  router.addRoute route.toRoute

/-- Register an array of pre-built `Route`s on a `Router`. -/
public def Router.addRoutes {S : Type} (router : Router S) (routes : Array (Route S)) : Router S :=
  { router with routes := router.routes ++ routes }

/-- Apply an outer homogeneous `Middleware S S` to all currently registered routes on `router`. -/
public def Router.use {S : Type} (router : Router S) (mw : Middleware S S) : Router S :=
  { router with routes := router.routes.map (·.withMiddleware mw) }

/-- Mount a child `Router SIn` onto `router` wrapped with a state-transforming `Middleware SOut SIn`. -/
public def Router.scope {SOut SIn : Type} (router : Router SOut)
    (mw : Middleware SOut SIn) (inner : Router SIn) : Router SOut :=
  router.addRoutes (inner.routes.map (·.withMiddleware mw))

/-- Register a pre-built `Route`. -/
public def Server.addRoute {S : Type} (server : Server S) (route : Route S) : Server S :=
  { server with routes := server.routes.push route }

/-- Register a pre-built `RouteExt` by erasing it to a `Route`. -/
public def Server.addRouteExt {SOut SIn I : Type} (server : Server SOut) (route : RouteExt SOut SIn I) : Server SOut :=
  server.addRoute route.toRoute

/-- Register an array of pre-built `Route`s. -/
public def Server.addRoutes {S : Type} (server : Server S) (routes : Array (Route S)) : Server S :=
  { server with routes := server.routes ++ routes }

/-- Mount a `Router S` onto `server`. -/
public def Server.addRouter {S : Type} (server : Server S) (router : Router S) : Server S :=
  server.addRoutes router.routes

/-- Mount a `Router SIn` onto `server` wrapped with a state-transforming `Middleware SOut SIn`. -/
public def Server.scope {SOut SIn : Type} (server : Server SOut)
    (mw : Middleware SOut SIn) (router : Router SIn) : Server SOut :=
  server.addRoutes (router.routes.map (·.withMiddleware mw))

/-- Apply an outer homogeneous `Middleware S S` to all currently registered routes on `server`. -/
public def Server.use {S : Type} (server : Server S) (mw : Middleware S S) : Server S :=
  { server with routes := server.routes.map (·.withMiddleware mw) }

/-- Register a GET endpoint handled by a `Handler S` action. -/
public def Server.get {S : Type} (server : Server S) (path : String) (handler : Handler S) : Server S :=
  server.route "GET" path handler

/-- Register a POST endpoint handled by a `Handler S` action. -/
public def Server.post {S : Type} (server : Server S) (path : String) (handler : Handler S) : Server S :=
  server.route "POST" path handler

/-- Register a GET endpoint handled by a pure `Request → Response` function. -/
public def Server.getPure {S : Type} (server : Server S) (path : String) (handler : Request → Response) : Server S :=
  server.get path (fun _ req => pure (handler req))

/-- Register a POST endpoint handled by a pure `Request → Response` function. -/
public def Server.postPure {S : Type} (server : Server S) (path : String) (handler : Request → Response) : Server S :=
  server.post path (fun _ req => pure (handler req))

end AppFrame.HTTP
