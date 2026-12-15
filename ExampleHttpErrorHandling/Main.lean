module

import AppFrame
import AppFrame.HTTP
import AppFrame.SDK
import AppFrame.Payload

open AppFrame

/-! ## Typed domain errors -/

@[api_error notFound 404,
  api_error alreadyExists 409 "An order with this ID already exists",
  api_error unavailable 503]
private inductive OrderError where
  | invalidOrder
  | notFound (orderId : String) (hint : Option String := none)
  | alreadyExists (orderId : String)
  | unavailable
  deriving Repr, BEq, Api.ApiError

@[api_error rateLimited 429]
private inductive RateLimitError where
  | rateLimited (retryAfterSeconds : Nat)
  deriving Repr, BEq, Api.ApiError

/-! ## Request & response payloads -/

private structure CreateOrderInput where
  orderId : String
  deriving Payload

private structure OrderDto where
  orderId : String
  status : String
  deriving Payload

/-! ## Handlers returning typed `Except` errors -/

@[http_route post "/api/orders"]
private def createOrder (input : CreateOrderInput) : IO (Except OrderError OrderDto) := do
  match input.orderId with
  | "" => return .error .invalidOrder
  | "existing" => return .error (.alreadyExists "existing")
  | "down" => return .error .unavailable
  | id => return .ok { orderId := id, status := "created" }

@[http_route get "/api/orders/lookup"]
private def lookupOrder (req : Api.Request) : Except OrderError OrderDto :=
  match req.queryParam "id" with
  | none => .error .invalidOrder
  | some "missing" => .error (.notFound "missing" (some "check archived orders"))
  | some id => .ok { orderId := id, status := "active" }

private def rateLimitMiddleware : Api.Middleware Unit Unit :=
  Api.Middleware.guardAppError fun _ req => do
    if req.meta "x-rate-limit" == some "exceeded" then
      return some (RateLimitError.rateLimited 60)
    return none

private def appRouter : Api.Router Unit :=
  Api.Router.empty
    |>.addRoute (createOrder.route |>.withMiddleware rateLimitMiddleware)
    |>.addRoute lookupOrder.route

public def main (args : List String) : IO Unit := do
  if args.contains "--emit-zod" then
    match SDK.ApiSpec.fromRouter appRouter with
    | .error err =>
      IO.eprintln s!"Schema extraction failed: {err}"
      IO.Process.exit 1
    | .ok spec =>
      let files := spec.emitTs
      IO.println "// --- types.ts ---"
      IO.println files.typesTs
      IO.println "// --- schemas.ts ---"
      IO.println files.schemasTs
      IO.println "// --- Route error metadata ---"
      for r in spec.routes do
        let errs := r.metadata.errors.toList.map (fun e => SDK.Zod.renderRef e.schema) |> String.intercalate ", "
        IO.println s!"// {r.label} ({r.operationId}) | errors=[{errs}]"
    return

  let addr := "127.0.0.1:3000"
  IO.println s!"Starting error-handling example on http://{addr}"
  IO.println "Try:"
  IO.println "  POST /api/orders {\"orderId\":\"ord-1\"}       -> 200"
  IO.println "  POST /api/orders {\"orderId\":\"existing\"}    -> 409 alreadyExists"
  IO.println "  POST /api/orders -H 'x-rate-limit: exceeded' -> 429 rateLimited"
  IO.println "  GET  /api/orders/lookup?id=missing           -> 404 notFound"
  HTTP.Server.new
    |>.addEndpoints appRouter.toHttpEndpoints
    |>.serve addr
