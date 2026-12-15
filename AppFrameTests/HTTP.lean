module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.Validation.Deriving
import AppFrame.Schema.Deriving
import AppFrame.Primitives.EmailAddress
import AppFrame.State
import AppFrame.HTTP
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.HTTP

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure HttpTestState where
  label : String
  deriving AppFrame.State.FromState

private structure TestCreateInput where
  id : String
  content : String
  deriving Lean.FromJson

private instance : AppFrame.Validation.Validatable TestCreateInput where
  validate x :=
    TestCreateInput.mk
      <$> AppFrame.Validation.field "id" (AppFrame.Validation.nonEmpty x.id)
      <*> AppFrame.Validation.field "content" (AppFrame.Validation.trimmedNonEmpty x.content)

private structure TestCreateOutput where
  id : String
  content : String
  label : String
  deriving Lean.ToJson

private structure TestQueryInput where
  q : String
  tag : Option String := none
  deriving Lean.FromJson

private instance : AppFrame.Validation.Validatable TestQueryInput where
  validate x :=
    TestQueryInput.mk
      <$> AppFrame.Validation.field "q" (AppFrame.Validation.trimmedNonEmpty x.q)
      <*> pure x.tag

private structure TestQueryAndBodyOutput where
  q : String
  id : String
  label : String
  deriving Lean.ToJson

@[http_route text get "/http-test-static"]
private def testStaticText : String :=
  "static-ok"

@[http_route post "/http-test-json-input"]
private def testJsonInput (input : TestCreateInput) (label : String) : TestCreateOutput :=
  { id := input.id, content := input.content, label }

@[http_route get "/http-test-query-input", query_param query]
private def testQueryInput (query : TestQueryInput) : String :=
  s!"query:{query.q}:{query.tag.getD ""}"

@[query_param query, http_route get "/http-test-query-reversed"]
private def testQueryReversed (query : TestQueryInput) : String :=
  s!"query-rev:{query.q}"

@[http_route post "/http-test-query-and-body", query_param query, body_param body]
private def testQueryAndBody (query : TestQueryInput) (body : TestCreateInput)
    (label : String) : TestQueryAndBodyOutput :=
  { q := query.q, id := body.id, label }

@[http_route text post "/http-test-text-body", body_param input]
private def testTextBody (input : TestCreateInput) : String :=
  s!"text-body:{input.id}:{input.content}"

private def appState : HttpTestState := { label := "http-unit" }

private def toHttpEndpoint! {SOut SIn : Type} (r : AppFrame.Api.Route SOut SIn) :
    IO (AppFrame.HTTP.Endpoint SOut) := do
  match r.toHttpEndpoint? with
  | some ep => pure ep
  | none => throw <| IO.userError s!"FAIL: route '{r.operationId}' has no HTTP binding"

@[test "Static routes return the configured status and body."]
public def testStaticRoute : IO Unit := do
  let r ← toHttpEndpoint! (testStaticText.route (S := HttpTestState))
  let res ← r.handler appState { method := "GET", path := "/http-test-static" }
  assertEq "static status" res.status 200
  assertEq "static body" res.body "static-ok"

@[test "JSON input and validation."]
public def testJsonInputAndValidation : IO Unit := do
  let jsonInputRoute ← toHttpEndpoint! (testJsonInput.route (S := HttpTestState))
  let jsonOkRes ← jsonInputRoute.handler appState {
    method := "POST"
    path := "/http-test-json-input"
    body := "{\"id\": \"item-1\", \"content\": \"hello\"}"
  }
  assertEq "http json ok status" jsonOkRes.status 200
  match Lean.Json.parse jsonOkRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http json ok]: invalid JSON '{jsonOkRes.body}': {err}"
  | .ok j =>
    expectField "http json ok" j "id" (Lean.Json.str "item-1")
    expectField "http json ok" j "content" (Lean.Json.str "hello")
    expectField "http json ok" j "label" (Lean.Json.str "http-unit")

  let jsonSyntaxErrRes ← jsonInputRoute.handler appState {
    method := "POST"
    path := "/http-test-json-input"
    body := "{bad"
  }
  assertEq "http json syntax 400" jsonSyntaxErrRes.status 400
  match Lean.Json.parse jsonSyntaxErrRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http json syntax 400]: invalid JSON '{jsonSyntaxErrRes.body}': {err}"
  | .ok j =>
    expectField "http json syntax 400" j "error" (Lean.Json.str "invalidJson")
    match j.getObjValAs? String "message" with
    | .ok _ => pure ()
    | .error err => throw <| IO.userError s!"FAIL [http json syntax 400]: missing message: {err}"

  let jsonShapeErrRes ← jsonInputRoute.handler appState {
    method := "POST"
    path := "/http-test-json-input"
    body := "{\"id\": 123}"
  }
  assertEq "http json shape 400" jsonShapeErrRes.status 400
  match Lean.Json.parse jsonShapeErrRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http json shape 400]: invalid JSON '{jsonShapeErrRes.body}': {err}"
  | .ok j =>
    expectField "http json shape 400" j "error" (Lean.Json.str "invalidJson")

  let jsonValErrRes ← jsonInputRoute.handler appState {
    method := "POST"
    path := "/http-test-json-input"
    body := "{\"id\": \"\", \"content\": \"   \"}"
  }
  assertEq "http json validation 422" jsonValErrRes.status 422
  match Lean.Json.parse jsonValErrRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http json validation 422]: invalid JSON '{jsonValErrRes.body}': {err}"
  | .ok j =>
    expectField "http json validation 422" j "error" (Lean.Json.str "validationFailed")
    match j.getObjValAs? (Array AppFrame.Validation.ValidationError) "details" with
    | .error err => throw <| IO.userError s!"FAIL [http json validation 422]: invalid details: {err}"
    | .ok details =>
      assertEq "http json validation 422 count" details.size 2
      assertTrue "http json validation 422 fields" (details[0]!.field == some "id" && details[1]!.field == some "content")

private structure RequestId where
  val : String
  deriving Repr, BEq

private structure TraceTag where
  val : String
  deriving Repr, BEq

@[http_route text get "/http-test-ctx"]
private def testCtxRoute (rid : RequestId) (tag : TraceTag) (state : HttpTestState) : String :=
  s!"{state.label}:{rid.val}:{tag.val}"

@[test "Route lifecycle."]
public def testRouteLifecycle : IO Unit := do
  let addHeaderMw : AppFrame.Api.Middleware HttpTestState HttpTestState :=
    AppFrame.Api.Middleware.ofFn fun next state req => do
      let res ← next state req
      return res.withHeader "x-mw" "applied"
  let blockMw : AppFrame.Api.Middleware HttpTestState HttpTestState := AppFrame.Api.Middleware.guard fun _ req => do
    if req.meta "x-block" == some "1" then
      return (AppFrame.Api.Response.text "blocked-before" (status := 401) |> some)
    return none
  let validateMw := AppFrame.Api.Route.validateCps (S := HttpTestState) (I := TestCreateInput)
    fun _ req k => AppFrame.Api.withValidatedJsonBody req k
  let afterMw :
      AppFrame.Api.Middleware
        (AppFrame.State.WithCtx (AppFrame.Api.Validated TestCreateInput) HttpTestState)
        (AppFrame.State.WithCtx (AppFrame.Api.Validated TestCreateInput) HttpTestState) :=
    AppFrame.Api.Middleware.ofFn fun next w req => do
      if w.ctx.val.id == "forbidden" then
        return AppFrame.Api.Response.text "blocked-after" (status := 403)
      let res ← next w req
      return res.withHeader "x-validated-id" w.ctx.val.id
  let baseRoute : AppFrame.Api.Route HttpTestState
      (AppFrame.State.WithCtx (AppFrame.Api.Validated TestCreateInput) HttpTestState) := {
    operationId := "routeDirect"
    http? := some { method := "POST", path := "/route-direct" }
    middleware := addHeaderMw |>.andThen blockMw |>.andThen validateMw
    handle := fun w _ => pure (AppFrame.Api.Response.text s!"ok:{w.inner.label}:{w.ctx.val.id}")
  }
  let route := baseRoute |>.withAfterValidation afterMw
  let router := AppFrame.Api.Router.empty
    |>.addRoute route
    |>.use (AppFrame.Api.Middleware.ofFn fun next state req => do
      let res ← next state req
      return res.withHeader "x-router-mw" "yes")
  let server := AppFrame.HTTP.Server.withState appState
    |>.addEndpoints router.toHttpEndpoints
  let some tr := server.endpoints[0]?
    | throw <| IO.userError "FAIL [Route]: expected 1 endpoint in server"
  let trBefore ← tr.handler appState { method := "POST", path := "/route-direct", headers := #[("x-block", "1")], body := "{bad" }
  assertEq "Route middleware block status" trBefore.status 401
  assertEq "Route middleware block body" trBefore.body "blocked-before"
  assertEq "Route outer middleware header on short-circuit" (trBefore.headers.find? (·.1 == "x-mw") |>.map (·.2)) (some "applied")
  assertEq "Route router.use header on short-circuit" (trBefore.headers.find? (·.1 == "x-router-mw") |>.map (·.2)) (some "yes")
  let trValErr ← tr.handler appState { method := "POST", path := "/route-direct", body := "{\"id\":\"\",\"content\":\"x\"}" }
  assertEq "Route validate status" trValErr.status 422
  let trAfter ← tr.handler appState { method := "POST", path := "/route-direct", body := "{\"id\":\"forbidden\",\"content\":\"x\"}" }
  assertEq "Route afterValidation status" trAfter.status 403
  assertEq "Route afterValidation body" trAfter.body "blocked-after"
  let trOk ← tr.handler appState { method := "POST", path := "/route-direct", body := "{\"id\":\"ok-1\",\"content\":\"x\"}" }
  assertEq "Route handle status" trOk.status 200
  assertEq "Route handle body" trOk.body "ok:http-unit:ok-1"
  assertEq "Route handle header" (trOk.headers.find? (·.1 == "x-mw") |>.map (·.2)) (some "applied")
  assertEq "Route afterValidation response header" (trOk.headers.find? (·.1 == "x-validated-id") |>.map (·.2)) (some "ok-1")

@[test "Query params and attributes."]
public def testQueryParamsAndAttributes : IO Unit := do
  let qReq : AppFrame.HTTP.Request := {
    method := "GET"
    path := "/q"
    query := "a=hello+world&b=foo%20bar%3Dbaz&utf8=%C3%A4"
  }
  assertEq "queryParam a" (qReq.queryParam "a") (some "hello world")
  assertEq "queryParam b" (qReq.queryParam "b") (some "foo bar=baz")
  assertEq "queryParam utf8" (qReq.queryParam "utf8") (some "ä")
  assertEq "queryParam missing" (qReq.queryParam "missing") none

  let queryRoute ← toHttpEndpoint! (testQueryInput.route (S := HttpTestState))
  let queryOkRes ← queryRoute.handler appState {
    method := "GET"
    path := "/http-test-query-input"
    query := "q=hello+lean&tag=v1"
  }
  assertEq "http query ok status" queryOkRes.status 200
  assertEq "http query ok body" queryOkRes.body "\"query:hello lean:v1\""

  let queryMissingRes ← queryRoute.handler appState {
    method := "GET"
    path := "/http-test-query-input"
    query := ""
  }
  assertEq "http query missing 400" queryMissingRes.status 400
  match Lean.Json.parse queryMissingRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http query missing 400]: invalid JSON '{queryMissingRes.body}': {err}"
  | .ok j => expectField "http query missing 400" j "error" (Lean.Json.str "invalidQuery")

  let queryValErrRes ← queryRoute.handler appState {
    method := "GET"
    path := "/http-test-query-input"
    query := "q=%20%20"
  }
  assertEq "http query validation 422" queryValErrRes.status 422
  match Lean.Json.parse queryValErrRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http query validation 422]: invalid JSON '{queryValErrRes.body}': {err}"
  | .ok j => expectField "http query validation 422" j "error" (Lean.Json.str "validationFailed")

  let queryRevRoute ← toHttpEndpoint! (testQueryReversed.route (S := HttpTestState))
  let queryRevRes ← queryRevRoute.handler appState {
    method := "GET"
    path := "/http-test-query-reversed"
    query := "q=ok"
  }
  assertEq "http query reversed status" queryRevRes.status 200
  assertEq "http query reversed body" queryRevRes.body "\"query-rev:ok\""

  let queryAndBodyRoute ← toHttpEndpoint! (testQueryAndBody.route (S := HttpTestState))
  let qbRes ← queryAndBodyRoute.handler appState {
    method := "POST"
    path := "/http-test-query-and-body"
    query := "q=search"
    body := "{\"id\":\"b1\",\"content\":\"ok\"}"
  }
  assertEq "http query+body status" qbRes.status 200
  match Lean.Json.parse qbRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http query+body]: invalid JSON '{qbRes.body}': {err}"
  | .ok j =>
    expectField "http query+body" j "q" (Lean.Json.str "search")
    expectField "http query+body" j "id" (Lean.Json.str "b1")
    expectField "http query+body" j "label" (Lean.Json.str "http-unit")

  let textBodyRoute ← toHttpEndpoint! (testTextBody.route (S := HttpTestState))
  let textBodyRes ← textBodyRoute.handler appState {
    method := "POST"
    path := "/http-test-text-body"
    body := "{\"id\":\"t1\",\"content\":\"hello\"}"
  }
  assertEq "http text body status" textBodyRes.status 200
  assertEq "http text body" textBodyRes.body "text-body:t1:hello"

@[test "Route builders."]
public def testRouteBuilders : IO Unit := do
  let plainText : AppFrame.Api.Route HttpTestState (AppFrame.State.WithCtx (AppFrame.Api.Validated Unit) HttpTestState) :=
    AppFrame.Api.Route.text "plainText" ("plain-ok" : String) (http? := some { method := "GET", path := "/plain-text" })
  let plainTextEp ← toHttpEndpoint! plainText
  let plainTextRes ← plainTextEp.handler appState { method := "GET", path := "/plain-text" }
  assertEq "Route.text 0-arg status" plainTextRes.status 200
  assertEq "Route.text 0-arg body" plainTextRes.body "plain-ok"

  let plainJson : AppFrame.Api.Route HttpTestState (AppFrame.State.WithCtx (AppFrame.Api.Validated TestCreateInput) HttpTestState) :=
    AppFrame.Api.Route.json "plainJson" (fun (input : TestCreateInput) => s!"plain:{input.id}")
        (http? := some { method := "POST", path := "/plain-json" })
      |>.withAfterValidationGuard fun _ _ input =>
        if input.id == "denied" then
          AppFrame.Api.Response.text "denied" (status := 403) |> some |> pure
        else
          pure none
  let plainJsonEp ← toHttpEndpoint! plainJson
  let plainJsonDenied ← plainJsonEp.handler appState {
    method := "POST"
    path := "/plain-json"
    body := "{\"id\":\"denied\",\"content\":\"x\"}"
  }
  assertEq "Route.json afterValidation status" plainJsonDenied.status 403
  assertEq "Route.json afterValidation body" plainJsonDenied.body "denied"

  let plainJsonOk ← plainJsonEp.handler appState {
    method := "POST"
    path := "/plain-json"
    body := "{\"id\":\"p1\",\"content\":\"x\"}"
  }
  assertEq "Route.json ok status" plainJsonOk.status 200
  assertEq "Route.json ok body" plainJsonOk.body "\"plain:p1\""

  let plainQueryBody : AppFrame.Api.Route HttpTestState
      (AppFrame.State.WithCtx (AppFrame.Api.Validated (TestQueryInput × TestCreateInput)) HttpTestState) :=
    AppFrame.Api.Route.json "plainQb"
      (fun (q : AppFrame.Api.Query TestQueryInput) (b : AppFrame.Api.Body TestCreateInput) =>
        s!"{q.val.q}:{b.val.id}")
      (http? := some { method := "POST", path := "/plain-qb" })
  let plainQueryBodyEp ← toHttpEndpoint! plainQueryBody
  let plainQbRes ← plainQueryBodyEp.handler appState {
    method := "POST"
    path := "/plain-qb"
    query := "q=hello"
    body := "{\"id\":\"b2\",\"content\":\"ok\"}"
  }
  assertEq "Route.json Query+Body status" plainQbRes.status 200
  assertEq "Route.json Query+Body body" plainQbRes.body "\"hello:b2\""

@[test "Typed middleware stack."]
public def testTypedMiddlewareStack : IO Unit := do
  let withRequestId {S : Type} : AppFrame.Api.Middleware S (AppFrame.State.WithCtx RequestId S) :=
    AppFrame.Api.Middleware.ofFn fun next state req => do
      let rid : RequestId := { val := req.meta "x-request-id" |>.getD "gen-0" }
      let res ← next { ctx := rid, inner := state } req
      return res.withHeader "x-request-id" rid.val
  let withTraceTag {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.Api.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    AppFrame.Api.Middleware.ofFn fun next state req => do
      let rid : RequestId := AppFrame.State.FromState.fromState state
      next { ctx := { val := s!"trace-{rid.val}" }, inner := state } req
  let stack := withRequestId |>.andThen withTraceTag
  let router := AppFrame.Api.Router.empty
    |>.scope stack (AppFrame.Api.Router.empty |>.addRoute testCtxRoute.route)
  let server := AppFrame.HTTP.Server.withState appState
    |>.addEndpoints router.toHttpEndpoints
  let some endpoint := server.endpoints[0]?
    | throw <| IO.userError "FAIL [typedMiddlewareStack]: expected 1 endpoint"
  let res ← endpoint.handler appState { method := "GET", path := "/http-test-ctx", headers := #[("x-request-id", "req-42")] }
  assertEq "typed middleware stack status" res.status 200
  assertEq "typed middleware stack body" res.body "http-unit:req-42:trace-req-42"
  assertEq "typed middleware stack response header"
    (res.headers.find? (·.1 == "x-request-id") |>.map (·.2)) (some "req-42")

@[test "Middleware composition preserves route metadata."]
public def testMiddlewareRouteMeta : IO Unit := do
  let makeBatchable : AppFrame.Api.Middleware HttpTestState HttpTestState :=
    AppFrame.Api.Middleware.id |>.withMeta fun m => { m with batchable := true }
  let makeNonBatchable : AppFrame.Api.Middleware HttpTestState HttpTestState :=
    AppFrame.Api.Middleware.id |>.withMeta fun m => { m with batchable := false }
  let makeTransactional : AppFrame.Api.Middleware HttpTestState HttpTestState :=
    AppFrame.Api.Middleware.id |>.withMeta fun m => { m with transactional := true }

  let base := AppFrame.Api.Route.ofHandler (S := HttpTestState) "metaOp"
    (fun _ _ => pure (AppFrame.Api.Response.text "ok"))
    (http? := some { method := "GET", path := "/meta" })
    |>.withBatchable false

  -- Middleware can enable batchable := true and update transactional
  let r1 := base
    |>.withMiddleware makeBatchable
    |>.withAfterValidation makeTransactional
  assertEq "middleware sets batchable := true" r1.metadata.batchable true
  assertEq "afterValidation sets transactional := true" r1.metadata.transactional true

  -- Outer middleware in `andThen` overrides inner middleware
  let composed := makeNonBatchable |>.andThen makeBatchable
  let r2 := base |>.withMiddleware composed
  assertEq "outer andThen overrides inner batchable" r2.metadata.batchable false

  -- Router.use and Router.scope propagate RouteMeta
  let scopedRouter := AppFrame.Api.Router.empty
    |>.scope AppFrame.Api.Middleware.id (AppFrame.Api.Router.empty |>.addRoute base)
    |>.use makeBatchable
  let some scopedRoute := scopedRouter.routes[0]?
    | throw <| IO.userError "FAIL [middlewareRouteMeta]: expected 1 route"
  assertEq "Router.scope preserves operationId" scopedRoute.operationId "metaOp"
  assertEq "Router.use sets batchable := true" scopedRoute.metadata.batchable true

  -- SchemaExpr metadata fields propagate across Route, RouteMeta, Middleware, and Router
  let qSchema := AppFrame.Schema.SchemaExpr.object #[("q", .string, false)] none
  let bSchema := AppFrame.Schema.SchemaExpr.object #[("id", .uuid, false)] none
  let oSchema := AppFrame.Schema.SchemaExpr.object #[("ok", .boolean, false)] none
  let setSchemas : AppFrame.Api.Middleware HttpTestState HttpTestState :=
    AppFrame.Api.Middleware.id |>.withMeta fun m =>
      { m with
        querySchema := some qSchema
        bodySchema := some bSchema }
  let rSchemas := base
    |>.withOutputSchema oSchema
    |>.withMiddleware setSchemas
  assertEq "route querySchema set by middleware" rSchemas.metadata.querySchema (some qSchema)
  assertEq "route bodySchema set by middleware" rSchemas.metadata.bodySchema (some bSchema)
  assertEq "route outputSchema set by withOutputSchema" rSchemas.metadata.outputSchema (some oSchema)

  let rDirect := base
    |>.withQuerySchema qSchema
    |>.withBodySchema bSchema
    |>.withOutputSchema oSchema
  assertEq "Route.withQuerySchema" rDirect.metadata.querySchema (some qSchema)
  assertEq "Route.withBodySchema" rDirect.metadata.bodySchema (some bSchema)
  assertEq "Route.withOutputSchema" rDirect.metadata.outputSchema (some oSchema)

private structure ZodQueryInput where
  search : String
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Schema.Schema

private structure ZodBodyInput where
  count : Nat
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Schema.Schema

private structure ZodOutput where
  ok : Bool
  deriving Lean.ToJson, AppFrame.Schema.Schema

@[http_route post "/http-test-zod-schemas", query_param query, body_param body]
private def testZodSchemasRoute (query : ZodQueryInput) (body : ZodBodyInput)
    (label : String) : IO ZodOutput :=
  pure { ok := !query.search.isEmpty && body.count > 0 && !label.isEmpty }

@[test "Route schema derivation."]
public def testRouteSchemaDerivation : IO Unit := do
  -- TextMode 0-arg route populates outputSchema := some .string
  let staticR : AppFrame.Api.Route HttpTestState _ := testStaticText.route
  assertEq "static text querySchema" staticR.metadata.querySchema none
  assertEq "static text bodySchema" staticR.metadata.bodySchema none
  assertEq "static text outputSchema" staticR.metadata.outputSchema (some .string)

  -- State params (label : String) must NOT populate bodySchema even though String has ZodSchema
  let noZodR : AppFrame.Api.Route HttpTestState _ := testJsonInput.route
  assertEq "non-Zod body querySchema" noZodR.metadata.querySchema none
  assertEq "non-Zod body with String state bodySchema" noZodR.metadata.bodySchema none
  assertEq "non-Zod output outputSchema" noZodR.metadata.outputSchema none

  -- Schema-equipped query, body, and IO output populate RouteMeta automatically
  let zodR : AppFrame.Api.Route HttpTestState _ := testZodSchemasRoute.route
  assertEq "derived querySchema" zodR.metadata.querySchema
    (some (AppFrame.Schema.Schema.schema ZodQueryInput))
  assertEq "derived bodySchema" zodR.metadata.bodySchema
    (some (AppFrame.Schema.Schema.schema ZodBodyInput))
  assertEq "derived outputSchema" zodR.metadata.outputSchema
    (some (AppFrame.Schema.Schema.schema ZodOutput))

@[test "Middleware helpers."]
public def testMiddlewareHelpers : IO Unit := do
  let seen ← IO.mkRef ("" : String)
  let withRequestId : AppFrame.Api.Middleware HttpTestState (AppFrame.State.WithCtx RequestId HttpTestState) :=
    AppFrame.Api.Middleware.provideRequest fun req =>
      { val := req.meta "x-request-id" |>.getD "gen-0" }
  let withTraceTag {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.Api.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    AppFrame.Api.Middleware.provide fun state _ =>
      let rid : RequestId := AppFrame.State.FromState.fromState state
      { val := s!"trace-{rid.val}" }
  let recordBefore {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.Api.Middleware S S :=
    AppFrame.Api.Middleware.before fun state req => do
      let rid : RequestId := AppFrame.State.FromState.fromState state
      let method := req.http?.map (·.method) |>.getD "API"
      seen.set s!"{method}:{rid.val}"

  let route ← toHttpEndpoint! (testCtxRoute.route
    |>.withMiddleware recordBefore
    |>.withMiddleware withTraceTag
    |>.withMiddleware withRequestId)
  let res ← route.handler appState { method := "GET", path := "/http-test-ctx", headers := #[("x-request-id", "r-99")] }
  assertEq "middleware helpers status" res.status 200
  assertEq "middleware helpers body" res.body "http-unit:r-99:trace-r-99"
  assertEq "middleware before side effect" (← seen.get) "GET:r-99"

  -- provideIO and provideExcept
  let withReqIdIO : AppFrame.Api.Middleware HttpTestState (AppFrame.State.WithCtx RequestId HttpTestState) :=
    AppFrame.Api.Middleware.provideIO fun _ req =>
      pure { val := req.meta "x-request-id" |>.getD "io-0" }
  let withTraceExcept {S : Type} :
      AppFrame.Api.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    AppFrame.Api.Middleware.provideExcept fun _ req => do
      match req.meta "x-trace" with
      | some t => pure (.ok { val := t })
      | none => pure (.error (AppFrame.Api.Response.text "missing x-trace" (status := 400)))
  let exceptRoute ← toHttpEndpoint! (testCtxRoute.route
    |>.withMiddleware withTraceExcept
    |>.withMiddleware withReqIdIO)
  let errRes ← exceptRoute.handler appState { method := "GET", path := "/http-test-ctx" }
  assertEq "provideExcept error status" errRes.status 400
  assertEq "provideExcept error body" errRes.body "missing x-trace"
  let okRes ← exceptRoute.handler appState {
    method := "GET"
    path := "/http-test-ctx"
    headers := #[("x-request-id", "r-7"), ("x-trace", "t-7")]
  }
  assertEq "provideExcept ok status" okRes.status 200
  assertEq "provideExcept ok body" okRes.body "http-unit:r-7:t-7"

  -- Dependency-injected Middleware.beforeFn on Route
  let logDi (rid : RequestId) (tag : TraceTag) (req : AppFrame.HTTP.Request) : IO Unit :=
    seen.set s!"di:{req.method}:{rid.val}:{tag.val}"
  let diRoute ← toHttpEndpoint! (testCtxRoute.route
    |>.withMiddleware (AppFrame.Api.Middleware.beforeFn logDi)
    |>.withMiddleware (AppFrame.Api.Middleware.provide fun state _ =>
      let rid : RequestId := AppFrame.State.FromState.fromState state
      ({ val := s!"di-{rid.val}" } : TraceTag))
    |>.withMiddleware (AppFrame.Api.Middleware.provideRequest fun req =>
      ({ val := req.meta "x-request-id" |>.getD "di-0" } : RequestId)))
  let diRes ← diRoute.handler appState {
    method := "GET"
    path := "/http-test-ctx"
    headers := #[("x-request-id", "d-2")]
  }
  assertEq "Route Middleware.beforeFn status" diRes.status 200
  assertEq "Route Middleware.beforeFn body" diRes.body "http-unit:d-2:di-d-2"
  assertEq "Route Middleware.beforeFn side effect" (← seen.get) "di:GET:d-2:di-d-2"

  -- Router.withMiddleware with Middleware.provideRequest / provide / beforeFn
  let router : AppFrame.Api.Router HttpTestState := AppFrame.Api.Router.empty
    |>.addRoute testCtxRoute.route
    |>.addRoute testStaticText.route
    |>.withMiddleware (AppFrame.Api.Middleware.beforeFn logDi)
    |>.withMiddleware (AppFrame.Api.Middleware.provide fun state _ =>
      let rid : RequestId := AppFrame.State.FromState.fromState state
      ({ val := s!"router-{rid.val}" } : TraceTag))
    |>.withMiddleware (AppFrame.Api.Middleware.provideRequest fun req =>
      ({ val := req.meta "x-request-id" |>.getD "r-0" } : RequestId))
  let endpoints := router.toHttpEndpoints
  let some ep0 := endpoints[0]?
    | throw <| IO.userError "FAIL [middlewareHelpers]: expected router endpoint 0"
  let some ep1 := endpoints[1]?
    | throw <| IO.userError "FAIL [middlewareHelpers]: expected router endpoint 1"
  let rRes0 ← ep0.handler appState { method := "GET", path := "/http-test-ctx", headers := #[("x-request-id", "d-3")] }
  assertEq "Router.withMiddleware ctx status" rRes0.status 200
  assertEq "Router.withMiddleware ctx body" rRes0.body "http-unit:d-3:router-d-3"
  assertEq "Router.withMiddleware beforeFn side effect" (← seen.get) "di:GET:d-3:router-d-3"
  let rRes1 ← ep1.handler appState { method := "GET", path := "/http-test-static" }
  assertEq "Router.withMiddleware static status" rRes1.status 200
  assertEq "Router.withMiddleware static body" rRes1.body "static-ok"
  assertEq "Router.withMiddleware static side effect" (← seen.get) "di:GET:r-0:router-r-0"

@[api_error notFound 404,
  api_error alreadyExists 409 "An order with this ID already exists",
  api_error unavailable 503]
private inductive TestOrderError where
  | invalidOrder
  | notFound (orderId : String) (hint : Option String := none)
  | alreadyExists (orderId : String) (contact : AppFrame.Primitives.EmailAddress)
  | unavailable
  deriving Repr, BEq, AppFrame.Api.ApiError

@[api_error rateLimited 429]
private inductive TestRateLimitError where
  | rateLimited (retryAfterSeconds : Nat)
  deriving Repr, BEq, AppFrame.Api.ApiError

@[api_error notFound 404]
private inductive TestCollidingError where
  | notFound
  deriving Repr, BEq, AppFrame.Api.ApiError

private inductive TestOverrideError where
  | custom (detail : String)
  deriving Repr, BEq, AppFrame.Api.ApiError

private instance : AppFrame.Api.ApiError TestOverrideError where
  toResponse
    | .custom detail =>
      AppFrame.Api.ApiError.jsonResponse
        (status := 418)
        (code := "custom")
        (message := some s!"override:{detail}")
  errorSpecs := #[{
    schema := .named "TestOverrideError" <| .object #[
      ("error", .literal "custom", false),
      ("message", .string, false)
    ] none
    variants := #[{ code := "custom", status := 418 }]
  }]

private structure TestOrderRequest where
  orderId : String
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Schema.Schema

private structure TestOrderDto where
  orderId : String
  deriving Lean.ToJson, AppFrame.Schema.Schema

@[http_route post "/orders/find"]
private def findOrderRoute (req : TestOrderRequest) : IO (Except TestOrderError TestOrderDto) := do
  match req.orderId with
  | "bad" => return .error .invalidOrder
  | "missing" => return .error (.notFound "missing")
  | "missing-hint" => return .error (.notFound "missing-hint" (some "check archive"))
  | "dup" => return .error (.alreadyExists "dup" { value := "ops@example.com" })
  | "down" => return .error .unavailable
  | id => return .ok { orderId := id }

@[http_route post "/orders/sum"]
private def sumErrorRoute (req : TestOrderRequest) :
    Except (TestOrderError ⊕ TestRateLimitError) TestOrderDto :=
  if req.orderId == "slow" then
    .error (.inr (.rateLimited 30))
  else if req.orderId == "missing" then
    .error (.inl (.notFound "missing"))
  else
    .ok { orderId := req.orderId }

@[http_route get "/orders/override"]
private def overrideErrorRoute : Except TestOverrideError TestOrderDto :=
  .error (.custom "teapot")

@[test "Typed API errors."]
public def testTypedApiErrors : IO Unit := do
  -- Derived ApiError: default 400, custom 404 with Option none/some, 409 static message + payload, 503 nullary, 200 ok
  let route : AppFrame.Api.Route Unit _ := findOrderRoute.route
  let ep ← toHttpEndpoint! route

  let okRes ← ep.handler () { method := "POST", path := "/orders/find", body := "{\"orderId\":\"ord-1\"}" }
  assertEq "typed error ok status" okRes.status 200
  assertEq "typed error ok body" okRes.body "{\"orderId\":\"ord-1\"}"

  let default400 ← ep.handler () { method := "POST", path := "/orders/find", body := "{\"orderId\":\"bad\"}" }
  assertEq "typed error default 400 status" default400.status 400
  assertEq "typed error default 400 body" default400.body "{\"error\":\"invalidOrder\"}"

  let notFoundNone ← ep.handler () { method := "POST", path := "/orders/find", body := "{\"orderId\":\"missing\"}" }
  assertEq "typed error 404 status" notFoundNone.status 404
  match Lean.Json.parse notFoundNone.body with
  | .error err => throw <| IO.userError s!"FAIL [404 none]: {err}"
  | .ok j =>
    expectField "404 none error" j "error" (Lean.Json.str "notFound")
    expectField "404 none orderId" j "orderId" (Lean.Json.str "missing")
    assertTrue "404 none omits hint" (!(j.getObjVal? "hint" |>.isOk))

  let notFoundHint ← ep.handler () { method := "POST", path := "/orders/find", body := "{\"orderId\":\"missing-hint\"}" }
  assertEq "typed error 404 hint status" notFoundHint.status 404
  match Lean.Json.parse notFoundHint.body with
  | .error err => throw <| IO.userError s!"FAIL [404 hint]: {err}"
  | .ok j =>
    expectField "404 hint error" j "error" (Lean.Json.str "notFound")
    expectField "404 hint value" j "hint" (Lean.Json.str "check archive")

  let conflictRes ← ep.handler () { method := "POST", path := "/orders/find", body := "{\"orderId\":\"dup\"}" }
  assertEq "typed error 409 status" conflictRes.status 409
  match Lean.Json.parse conflictRes.body with
  | .error err => throw <| IO.userError s!"FAIL [409]: {err}"
  | .ok j =>
    expectField "409 error" j "error" (Lean.Json.str "alreadyExists")
    expectField "409 orderId" j "orderId" (Lean.Json.str "dup")
    expectField "409 contact" j "contact" (Lean.Json.str "ops@example.com")
    expectField "409 message" j "message" (Lean.Json.str "An order with this ID already exists")

  let unavailRes ← ep.handler () { method := "POST", path := "/orders/find", body := "{\"orderId\":\"down\"}" }
  assertEq "typed error 503 status" unavailRes.status 503
  assertEq "typed error 503 body" unavailRes.body "{\"error\":\"unavailable\"}"

  -- Manual ApiError instance overrides low-priority derived instance
  let overrideEp ← toHttpEndpoint! (overrideErrorRoute.route (S := Unit))
  let overrideRes ← overrideEp.handler () { method := "GET", path := "/orders/override" }
  assertEq "override error status" overrideRes.status 418
  match Lean.Json.parse overrideRes.body with
  | .error err => throw <| IO.userError s!"FAIL [override]: {err}"
  | .ok j =>
    expectField "override error code" j "error" (Lean.Json.str "custom")
    expectField "override message" j "message" (Lean.Json.str "override:teapot")

  -- Sum composition ApiError (E1 ⊕ E2)
  let sumRoute : AppFrame.Api.Route Unit _ := sumErrorRoute.route
  let sumEp ← toHttpEndpoint! sumRoute
  let sum429 ← sumEp.handler () { method := "POST", path := "/orders/sum", body := "{\"orderId\":\"slow\"}" }
  assertEq "sum error 429 status" sum429.status 429
  match Lean.Json.parse sum429.body with
  | .error err => throw <| IO.userError s!"FAIL [sum 429]: {err}"
  | .ok j =>
    expectField "sum 429 code" j "error" (Lean.Json.str "rateLimited")
    expectField "sum 429 retryAfterSeconds" j "retryAfterSeconds" (Lean.Json.num 30)

  -- Middleware.guardAppError accumulates error specs into RouteMeta.errors
  let rateLimitMw : AppFrame.Api.Middleware Unit Unit :=
    AppFrame.Api.Middleware.guardAppError fun _ req => do
      if req.meta "x-limit" == some "1" then
        return some (TestRateLimitError.rateLimited 15)
      return none
  let guardedRoute := route |>.withMiddleware rateLimitMw
  let guardedEp ← toHttpEndpoint! guardedRoute
  let guarded429 ← guardedEp.handler () {
    method := "POST"
    path := "/orders/find"
    headers := #[("x-limit", "1")]
    body := "{bad"
  }
  assertEq "guardAppError status" guarded429.status 429
  let errCodes := guardedRoute.metadata.errors.flatMap (fun s => s.variants.map (·.code))
  assertEq "RouteMeta accumulated error codes" errCodes
    #["invalidJson", "validationFailed", "invalidOrder", "notFound", "alreadyExists", "unavailable", "rateLimited"]

@[api_route]
private def transportEcho (input : TestCreateInput) (label : String) : TestCreateOutput :=
  { id := input.id, content := input.content, label }

@[api_route text]
private def requiresHttpReq (req : AppFrame.HTTP.Request) : String :=
  s!"{req.method}:{req.path}"

@[test "Transport-agnostic Api routes and HTTP adapter."]
public def testApiTransportAgnostic : IO Unit := do
  -- `@[api_route]` produces a route with `http? := none`
  let rApi : AppFrame.Api.Route HttpTestState _ := transportEcho.route
  assertEq "api_route operationId" rApi.operationId "transportEcho"
  assertTrue "api_route http? is none" rApi.http?.isNone

  -- Direct Api.Request execution with structured `.json` payload
  let apiRes ← rApi.toHandler appState {
    operationId := some "transportEcho"
    body := .json (Lean.Json.mkObj [("id", "a1"), ("content", "hello")])
  }
  assertEq "api_route ok" apiRes.ok true
  match apiRes.body with
  | .json j =>
    expectField "api_route id" j "id" (Lean.Json.str "a1")
    expectField "api_route label" j "label" (Lean.Json.str "http-unit")
  | _ => throw <| IO.userError "FAIL [api_route]: expected .json payload"

  -- Router.toHttpEndpoints skips `http? := none` routes and exposes `withHttp`-bound routes
  let boundRoute := rApi |>.withHttp "POST" "/transport-echo"
  let router := AppFrame.Api.Router.empty
    |>.addRoute rApi
    |>.addRoute boundRoute
  let eps := router.toHttpEndpoints
  assertEq "toHttpEndpoints skips unbound routes" eps.size 1
  let some ep := eps[0]?
    | throw <| IO.userError "FAIL [toHttpEndpoints]: missing bound endpoint"
  assertEq "bound method" ep.method "POST"
  assertEq "bound path" ep.path "/transport-echo"
  let httpRes ← ep.handler appState {
    method := "POST"
    path := "/transport-echo"
    body := "{\"id\":\"h1\",\"content\":\"via-http\"}"
  }
  assertEq "bound http status" httpRes.status 200
  match Lean.Json.parse httpRes.body with
  | .error err => throw <| IO.userError s!"FAIL [bound http]: {err}"
  | .ok j => expectField "bound http id" j "id" (Lean.Json.str "h1")

  -- Handler requesting `HTTP.Request` fails cleanly when invoked without HTTP context
  let rHttpOnly : AppFrame.Api.Route Unit _ := requiresHttpReq.route
  let noHttpRes ← rHttpOnly.toHandler () {}
  assertEq "missing http context ok" noHttpRes.ok false
  assertEq "missing http context errorCode?" noHttpRes.errorCode? (some "httpContextRequired")
  let httpOnlyEp ← toHttpEndpoint! (rHttpOnly |>.withHttp "GET" "/http-only")
  let withHttpRes ← httpOnlyEp.handler () { method := "GET", path := "/http-only" }
  assertEq "with http context status" withHttpRes.status 200
  assertEq "with http context body" withHttpRes.body "GET:/http-only"

end AppFrameTests.HTTP
