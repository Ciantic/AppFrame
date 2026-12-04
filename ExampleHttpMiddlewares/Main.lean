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

/-- Middleware that extracts `UserAgent` from the `user-agent` header and
attaches it to state via `State.WithCtx`. -/
private def withUserAgent {S : Type} :
    HTTP.Middleware S (State.WithCtx UserAgent S) :=
  HTTP.Middleware.ofFn fun next state req =>
    let ua : UserAgent := { value := req.header "user-agent" |>.getD "unknown" }
    next { ctx := ua, inner := state } req

/-- Middleware that extracts `RequestId` from the `x-request-id` header and
attaches it to state via `State.WithCtx`. -/
private def withRequestId {S : Type} :
    HTTP.Middleware S (State.WithCtx RequestId S) :=
  HTTP.Middleware.ofFn fun next state req =>
    let reqId : RequestId := { value := req.header "x-request-id" |>.getD "missing" }
    next { ctx := reqId, inner := state } req

/-- Middleware that reads both `RequestId` and `UserAgent` from `S` via `FromState`. -/
private def logContext {S : Type}
    [State.FromState S RequestId]
    [State.FromState S UserAgent] :
    HTTP.Middleware S S :=
  HTTP.Middleware.ofFn fun next state req => do
    let reqId : RequestId := State.FromState.fromState state
    let ua : UserAgent := State.FromState.fromState state
    IO.println s!"[{reqId.value}] {req.method} {req.path} ({ua.value})"
    next state req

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

public def main : IO Unit := do
  let addr := "127.0.0.1:3000"
  IO.println s!"Listening on http://{addr}"
  IO.println s!"  curl http://{addr}/user-agent"
  IO.println s!"  curl -H 'X-Request-Id: abc-123' http://{addr}/request-id"
  IO.println s!"  curl -H 'X-Request-Id: abc-123' http://{addr}/context"

  let router := HTTP.Router.empty
    |>.addRoute (showUserAgent.route |>.withMiddleware withUserAgent)
    |>.addRoute (showRequestId.route |>.withMiddleware withRequestId)
    |>.addRoute (
      showContext.route
        |>.withMiddleware logContext
        |>.withMiddleware withUserAgent
        |>.withMiddleware withRequestId
    )

  let server := HTTP.Server.new
    |>.addEndpoints router.toEndpoints
  server.serve addr
