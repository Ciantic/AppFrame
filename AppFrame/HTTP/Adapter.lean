module

public import AppFrame.Api.Core
public import AppFrame.Api.Route
public import AppFrame.Api.Router
public import AppFrame.Api.Error
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Helpers

namespace AppFrame.HTTP

/-- Convert an incoming HTTP wire `Request` into a transport-agnostic `Api.Request`. -/
public def fromHttpRequest (req : Request) (operationId? : Option String := none) : AppFrame.Api.Request :=
  { operationId := operationId?
    metadata := req.headers
    query := req.queryParams
    body := if req.body.isEmpty then .empty else .text req.body
    http? := some {
      method := req.method
      path := req.path
      rawQuery := req.query
      headers := req.headers
    } }

private def hasContentTypeHeader (headers : Array Header) : Bool :=
  headers.any fun (k, _) => k.toLower == "content-type"

/-- Convert an `Api.Response` into an HTTP wire `Response`. -/
public def toHttpResponse (res : AppFrame.Api.Response) : Response :=
  let status := (res.http?.map (·.status)).getD (if res.ok then 200 else 400)
  let baseHeaders := (res.http?.map (·.headers)).getD #[]
  match res.body with
  | .empty =>
    { status, headers := baseHeaders, body := "" }
  | .text s =>
    let headers :=
      if hasContentTypeHeader baseHeaders then baseHeaders
      else baseHeaders.push ("content-type", "text/plain; charset=utf-8")
    { status, headers, body := s }
  | .json j =>
    let headers :=
      if hasContentTypeHeader baseHeaders then baseHeaders
      else baseHeaders.push ("content-type", "application/json")
    { status, headers, body := j.compress }

public def renderBodyContentAsString : AppFrame.Api.BodyContent → String
  | .empty => ""
  | .text s => s
  | .json j => j.compress

/-- Allow `Api` handlers to extract `HTTP.Request` when invoked over HTTP;
returns a `400 httpContextRequired` error response if invoked over a non-HTTP transport. -/
public instance {S : Type} : AppFrame.Api.FromRequest S Request where
  withExtracted _ apiReq k :=
    match apiReq.http? with
    | some h =>
      k {
        method := h.method
        path := h.path
        query := h.rawQuery
        headers := h.headers
        body := renderBodyContentAsString apiReq.body
      }
    | none =>
      AppFrame.Api.ApiError.jsonResponse
        (status := 400)
        (code := "httpContextRequired")
        (message := some "This route requires an HTTP request context.")
      |> pure

end AppFrame.HTTP

namespace AppFrame.Api

/-- Lower an `Api.Route` with an `http?` binding into a server-ready `HTTP.Endpoint`,
returning `none` for transport-only routes (`http? := none`). -/
public def Route.toHttpEndpoint? {SOut SIn : Type} (route : Route SOut SIn) :
    Option (AppFrame.HTTP.Endpoint SOut) :=
  route.http?.map fun binding =>
    let apiHandler := route.toHandler
    { method := binding.method
      path := binding.path
      handler := fun state httpReq => do
        let apiReq := AppFrame.HTTP.fromHttpRequest httpReq (operationId? := some route.operationId)
        let apiRes ← apiHandler state apiReq
        return AppFrame.HTTP.toHttpResponse apiRes }

/-- Lower all HTTP-bound routes in `router` into server-ready `HTTP.Endpoint S` values.
Routes with `http? := none` are skipped. -/
public def Router.toHttpEndpoints {S : Type} (router : Router S) :
    Array (AppFrame.HTTP.Endpoint S) :=
  router.routes.filterMap (·.toHttpEndpoint?)

end AppFrame.Api
