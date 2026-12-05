module

import AppFrame.HTTP
import AppFrame.State

open AppFrame

/-- Structure extracted from `HTTP.Request` by middleware. -/
private structure UserAgent where
  value : String

/-- Structure extracted from `HTTP.Request` by middleware. -/
private structure RequestId where
  value : String

/-- Structure extracted per-route from `x-api-key`. -/
private structure Caller where
  name : String

/-- Extract `UserAgent` from the `user-agent` header. -/
private def getUserAgent (req : HTTP.Request) : UserAgent :=
  { value := req.header "user-agent" |>.getD "unknown" }

/-- Extract `RequestId` from the `x-request-id` header. -/
private def getRequestId (req : HTTP.Request) : RequestId :=
  { value := req.header "x-request-id" |>.getD "missing" }

/-- Log `RequestId`, HTTP method/path, and `UserAgent` before the handler runs. -/
private def logContext (reqId : RequestId) (ua : UserAgent) (req : HTTP.Request) : IO Unit :=
  IO.println s!"[{reqId.value}] {req.method} {req.path} ({ua.value})"

/-- Per-route extractor that checks `x-api-key` or short-circuits with `401`. -/
private def requireApiKey {S : Type} (_ : S) (req : HTTP.Request) :
    IO (Except HTTP.Response Caller) :=
  match req.header "x-api-key" with
  | some "secret" => pure (.ok { name := "admin" })
  | _ => pure (.error (HTTP.Response.text "Unauthorized" (status := 401)))

/-- Handler that receives the middleware-extracted `UserAgent` directly. -/
@[http_route text get "/user-agent"]
private def showUserAgent (ua : UserAgent) : String :=
  s!"Your User-Agent is: {ua.value}"

/-- Handler that receives the middleware-extracted `RequestId` directly. -/
@[http_route text get "/request-id"]
private def showRequestId (reqId : RequestId) : String :=
  s!"Your X-Request-Id is: {reqId.value}"

/-- Handler that receives both `UserAgent` and `RequestId` from composed middlewares. -/
@[http_route text get "/context"]
private def showContext (ua : UserAgent) (reqId : RequestId) : String :=
  s!"User-Agent: {ua.value}, X-Request-Id: {reqId.value}"

/-- Handler protected by a per-route `provideExcept` middleware. -/
@[http_route text get "/admin"]
private def showAdmin (caller : Caller) (reqId : RequestId) : String :=
  s!"Hello {caller.name} (request {reqId.value})"

public def main : IO Unit := do
  let addr := "127.0.0.1:3000"
  IO.println s!"Listening on http://{addr}"
  IO.println s!"  curl http://{addr}/user-agent"
  IO.println s!"  curl -H 'X-Request-Id: abc-123' http://{addr}/request-id"
  IO.println s!"  curl -H 'X-Request-Id: abc-123' http://{addr}/context"
  IO.println s!"  curl http://{addr}/admin"
  IO.println s!"  curl -H 'X-Api-Key: secret' -H 'X-Request-Id: abc-123' http://{addr}/admin"

  let router := HTTP.Router.empty
    |>.addRoute showUserAgent.route
    |>.addRoute showRequestId.route
    |>.addRoute showContext.route
    |>.addRoute (showAdmin.route |>.withMiddleware (.provideExcept requireApiKey))
    |>.withMiddleware (.beforeFn logContext)
    |>.withMiddleware (.provideRequest getUserAgent)
    |>.withMiddleware (.provideRequest getRequestId)

  let server := HTTP.Server.new
    |>.addEndpoints router.toEndpoints
  server.serve addr
