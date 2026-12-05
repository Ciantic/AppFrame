module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.Validation.Deriving
import AppFrame.Zod.Deriving
import AppFrame.Primitives.EmailAddress
import AppFrame.State
import AppFrame.HTTP
import AppFrame.SDK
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

@[http_route get "/http-test-query-input", http_query_param query]
private def testQueryInput (query : TestQueryInput) : String :=
  s!"query:{query.q}:{query.tag.getD ""}"

@[http_query_param query, http_route get "/http-test-query-reversed"]
private def testQueryReversed (query : TestQueryInput) : String :=
  s!"query-rev:{query.q}"

@[http_route post "/http-test-query-and-body", http_query_param query, http_body_param body]
private def testQueryAndBody (query : TestQueryInput) (body : TestCreateInput)
    (label : String) : TestQueryAndBodyOutput :=
  { q := query.q, id := body.id, label }

@[http_route text post "/http-test-text-body", http_body_param input]
private def testTextBody (input : TestCreateInput) : String :=
  s!"text-body:{input.id}:{input.content}"

private def appState : HttpTestState := { label := "http-unit" }

private def testStaticRoute : IO Unit := do
  let r : AppFrame.HTTP.Endpoint HttpTestState := testStaticText.route |>.toEndpoint
  let res ← r.handler appState { method := "GET", path := "/http-test-static" }
  assertEq "static status" res.status 200
  assertEq "static body" res.body "static-ok"

private def testJsonInputAndValidation : IO Unit := do
  let jsonInputRoute : AppFrame.HTTP.Endpoint HttpTestState := testJsonInput.route |>.toEndpoint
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

private def testRouteLifecycle : IO Unit := do
  let addHeaderMw : AppFrame.HTTP.Middleware HttpTestState HttpTestState :=
    AppFrame.HTTP.Middleware.ofFn fun next state req => do
      let res ← next state req
      return res.withHeader "x-mw" "applied"
  let blockMw : AppFrame.HTTP.Middleware HttpTestState HttpTestState := AppFrame.HTTP.Middleware.guard fun _ req => do
    if req.header "x-block" == some "1" then
      return (AppFrame.HTTP.Response.text "blocked-before" (status := 401) |> some)
    return none
  let validateMw := AppFrame.HTTP.Route.validateCps (S := HttpTestState) (I := TestCreateInput)
    fun _ req k => AppFrame.HTTP.withValidatedJsonBody req k
  let afterMw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState) :=
    AppFrame.HTTP.Middleware.ofFn fun next w req => do
      if w.ctx.val.id == "forbidden" then
        return AppFrame.HTTP.Response.text "blocked-after" (status := 403)
      let res ← next w req
      return res.withHeader "x-validated-id" w.ctx.val.id
  let baseRoute : AppFrame.HTTP.Route HttpTestState
      (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState) := {
    method := "POST"
    path := "/route-direct"
    middleware := addHeaderMw |>.andThen blockMw |>.andThen validateMw
    handle := fun w _ => pure (AppFrame.HTTP.Response.text s!"ok:{w.inner.label}:{w.ctx.val.id}")
  }
  let route := baseRoute |>.withAfterValidation afterMw
  let router := AppFrame.HTTP.Router.empty
    |>.addRoute route
    |>.use (AppFrame.HTTP.Middleware.ofFn fun next state req => do
      let res ← next state req
      return res.withHeader "x-router-mw" "yes")
  let server := AppFrame.HTTP.Server.withState appState
    |>.addEndpoints router.toEndpoints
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

private def testQueryParamsAndAttributes : IO Unit := do
  let qReq : AppFrame.HTTP.Request := {
    method := "GET"
    path := "/q"
    query := "a=hello+world&b=foo%20bar%3Dbaz&utf8=%C3%A4"
  }
  assertEq "queryParam a" (qReq.queryParam "a") (some "hello world")
  assertEq "queryParam b" (qReq.queryParam "b") (some "foo bar=baz")
  assertEq "queryParam utf8" (qReq.queryParam "utf8") (some "ä")
  assertEq "queryParam missing" (qReq.queryParam "missing") none

  let queryRoute : AppFrame.HTTP.Endpoint HttpTestState := testQueryInput.route |>.toEndpoint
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

  let queryRevRoute : AppFrame.HTTP.Endpoint HttpTestState := testQueryReversed.route |>.toEndpoint
  let queryRevRes ← queryRevRoute.handler appState {
    method := "GET"
    path := "/http-test-query-reversed"
    query := "q=ok"
  }
  assertEq "http query reversed status" queryRevRes.status 200
  assertEq "http query reversed body" queryRevRes.body "\"query-rev:ok\""

  let queryAndBodyRoute : AppFrame.HTTP.Endpoint HttpTestState := testQueryAndBody.route |>.toEndpoint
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

  let textBodyRoute : AppFrame.HTTP.Endpoint HttpTestState := testTextBody.route |>.toEndpoint
  let textBodyRes ← textBodyRoute.handler appState {
    method := "POST"
    path := "/http-test-text-body"
    body := "{\"id\":\"t1\",\"content\":\"hello\"}"
  }
  assertEq "http text body status" textBodyRes.status 200
  assertEq "http text body" textBodyRes.body "text-body:t1:hello"

private def testRouteBuilders : IO Unit := do
  let plainText : AppFrame.HTTP.Route HttpTestState (AppFrame.State.WithCtx (AppFrame.HTTP.Validated Unit) HttpTestState) :=
    AppFrame.HTTP.Route.text "GET" "/plain-text" ("plain-ok" : String)
  let plainTextRes ← plainText.toHandler appState { method := "GET", path := "/plain-text" }
  assertEq "Route.text 0-arg status" plainTextRes.status 200
  assertEq "Route.text 0-arg body" plainTextRes.body "plain-ok"

  let plainJson : AppFrame.HTTP.Route HttpTestState (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState) :=
    AppFrame.HTTP.Route.json "POST" "/plain-json" (fun (input : TestCreateInput) => s!"plain:{input.id}")
      |>.withAfterValidationGuard fun _ _ input =>
        if input.id == "denied" then
          AppFrame.HTTP.Response.text "denied" (status := 403) |> some |> pure
        else
          pure none
  let plainJsonDenied ← plainJson.toHandler appState {
    method := "POST"
    path := "/plain-json"
    body := "{\"id\":\"denied\",\"content\":\"x\"}"
  }
  assertEq "Route.json afterValidation status" plainJsonDenied.status 403
  assertEq "Route.json afterValidation body" plainJsonDenied.body "denied"

  let plainJsonOk ← plainJson.toHandler appState {
    method := "POST"
    path := "/plain-json"
    body := "{\"id\":\"p1\",\"content\":\"x\"}"
  }
  assertEq "Route.json ok status" plainJsonOk.status 200
  assertEq "Route.json ok body" plainJsonOk.body "\"plain:p1\""

  let plainQueryBody : AppFrame.HTTP.Route HttpTestState
      (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (TestQueryInput × TestCreateInput)) HttpTestState) :=
    AppFrame.HTTP.Route.json "POST" "/plain-qb"
      (fun (q : AppFrame.HTTP.Query TestQueryInput) (b : AppFrame.HTTP.Body TestCreateInput) =>
        s!"{q.val.q}:{b.val.id}")
  let plainQbRes ← plainQueryBody.toHandler appState {
    method := "POST"
    path := "/plain-qb"
    query := "q=hello"
    body := "{\"id\":\"b2\",\"content\":\"ok\"}"
  }
  assertEq "Route.json Query+Body status" plainQbRes.status 200
  assertEq "Route.json Query+Body body" plainQbRes.body "\"hello:b2\""

private def testTypedMiddlewareStack : IO Unit := do
  let withRequestId {S : Type} : AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx RequestId S) :=
    AppFrame.HTTP.Middleware.ofFn fun next state req => do
      let rid : RequestId := { val := req.header "x-request-id" |>.getD "gen-0" }
      let res ← next { ctx := rid, inner := state } req
      return res.withHeader "x-request-id" rid.val
  let withTraceTag {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    AppFrame.HTTP.Middleware.ofFn fun next state req => do
      let rid : RequestId := AppFrame.State.FromState.fromState state
      next { ctx := { val := s!"trace-{rid.val}" }, inner := state } req
  let stack := withRequestId |>.andThen withTraceTag
  let router := AppFrame.HTTP.Router.empty
    |>.scope stack (AppFrame.HTTP.Router.empty |>.addRoute testCtxRoute.route)
  let server := AppFrame.HTTP.Server.withState appState
    |>.addEndpoints router.toEndpoints
  let some endpoint := server.endpoints[0]?
    | throw <| IO.userError "FAIL [typedMiddlewareStack]: expected 1 endpoint"
  let res ← endpoint.handler appState { method := "GET", path := "/http-test-ctx", headers := #[("x-request-id", "req-42")] }
  assertEq "typed middleware stack status" res.status 200
  assertEq "typed middleware stack body" res.body "http-unit:req-42:trace-req-42"
  assertEq "typed middleware stack response header"
    (res.headers.find? (·.1 == "x-request-id") |>.map (·.2)) (some "req-42")

private def testMiddlewareRouteMeta : IO Unit := do
  let makeBatchable : AppFrame.HTTP.Middleware HttpTestState HttpTestState :=
    AppFrame.HTTP.Middleware.id |>.withMeta fun m => { m with batchable := true }
  let makeNonBatchable : AppFrame.HTTP.Middleware HttpTestState HttpTestState :=
    AppFrame.HTTP.Middleware.id |>.withMeta fun m => { m with batchable := false }
  let makeTransactional : AppFrame.HTTP.Middleware HttpTestState HttpTestState :=
    AppFrame.HTTP.Middleware.id |>.withMeta fun m => { m with transactional := true }
  let setOpId (opId : String) : AppFrame.HTTP.Middleware HttpTestState HttpTestState :=
    AppFrame.HTTP.Middleware.id |>.withMeta fun m => { m with operationId := some opId }

  let base := AppFrame.HTTP.Route.ofHandler (S := HttpTestState) "GET" "/meta"
    (fun _ _ => pure (AppFrame.HTTP.Response.text "ok"))
    |>.withBatchable false

  -- Middleware can enable batchable := true and update transactional / operationId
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
  let scopedRouter := AppFrame.HTTP.Router.empty
    |>.scope (setOpId "scopedOp") (AppFrame.HTTP.Router.empty |>.addRoute base)
    |>.use makeBatchable
  let some scopedRoute := scopedRouter.routes[0]?
    | throw <| IO.userError "FAIL [middlewareRouteMeta]: expected 1 route"
  assertEq "Router.scope sets operationId" scopedRoute.metadata.operationId (some "scopedOp")
  assertEq "Router.use sets batchable := true" scopedRoute.metadata.batchable true

  -- ZodExpr schema metadata fields propagate across Route, RouteMeta, Middleware, and Router
  let qSchema := AppFrame.Zod.ZodExpr.object #[("q", .string, false)] none
  let bSchema := AppFrame.Zod.ZodExpr.object #[("id", .uuid, false)] none
  let oSchema := AppFrame.Zod.ZodExpr.object #[("ok", .boolean, false)] none
  let setSchemas : AppFrame.HTTP.Middleware HttpTestState HttpTestState :=
    AppFrame.HTTP.Middleware.id |>.withMeta fun m =>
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
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Zod.ZodSchema

private structure ZodBodyInput where
  count : Nat
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Zod.ZodSchema

private structure ZodOutput where
  ok : Bool
  deriving Lean.ToJson, AppFrame.Zod.ZodSchema

@[http_route post "/http-test-zod-schemas", http_query_param query, http_body_param body]
private def testZodSchemasRoute (query : ZodQueryInput) (body : ZodBodyInput)
    (label : String) : IO ZodOutput :=
  pure { ok := !query.search.isEmpty && body.count > 0 && !label.isEmpty }

private def testRouteSchemaDerivation : IO Unit := do
  -- TextMode 0-arg route populates outputSchema := some .string
  let staticR : AppFrame.HTTP.Route HttpTestState _ := testStaticText.route
  assertEq "static text querySchema" staticR.metadata.querySchema none
  assertEq "static text bodySchema" staticR.metadata.bodySchema none
  assertEq "static text outputSchema" staticR.metadata.outputSchema (some .string)

  -- State params (label : String) must NOT populate bodySchema even though String has ZodSchema
  let noZodR : AppFrame.HTTP.Route HttpTestState _ := testJsonInput.route
  assertEq "non-Zod body querySchema" noZodR.metadata.querySchema none
  assertEq "non-Zod body with String state bodySchema" noZodR.metadata.bodySchema none
  assertEq "non-Zod output outputSchema" noZodR.metadata.outputSchema none

  -- ZodSchema-equipped query, body, and IO output populate RouteMeta automatically
  let zodR : AppFrame.HTTP.Route HttpTestState _ := testZodSchemasRoute.route
  assertEq "derived querySchema" zodR.metadata.querySchema
    (some (AppFrame.Zod.ZodSchema.schema ZodQueryInput))
  assertEq "derived bodySchema" zodR.metadata.bodySchema
    (some (AppFrame.Zod.ZodSchema.schema ZodBodyInput))
  assertEq "derived outputSchema" zodR.metadata.outputSchema
    (some (AppFrame.Zod.ZodSchema.schema ZodOutput))

private structure CreateContactInput where
  email : AppFrame.Primitives.EmailAddress
  name : String
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Zod.ZodSchema

private structure ContactDto where
  email : AppFrame.Primitives.EmailAddress
  name : String
  deriving Lean.ToJson, AppFrame.Zod.ZodSchema

@[http_route post "/contacts"]
private def createContactRoute (body : CreateContactInput) : ContactDto :=
  { email := body.email, name := body.name }

@[http_route get "/contacts"]
private def listContactsRoute : Array ContactDto :=
  #[]

private def testRouterZodExtraction : IO Unit := do
  -- Router with multiple routes sharing EmailAddress and a composite Array ContactDto output
  let contactRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute createContactRoute.route
    |>.addRoute listContactsRoute.route
  let stateRouter : AppFrame.HTTP.Router HttpTestState := AppFrame.HTTP.Router.empty
    |>.addRoute testZodSchemasRoute.route
    |>.addRoute testStaticText.route

  -- Single router extraction
  let contactSchemas ←
    match AppFrame.SDK.extractZodSchemas contactRouter with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"FAIL [routerZod]: unexpected error: {err}"
  assertEq "contactRouter schema names" contactSchemas.registry.names
    #["EmailAddress", "CreateContactInput", "ContactDto", "InvalidJsonError", "ValidationError", "ValidationFailedError"]
  assertEq "contactRouter route count" contactSchemas.routes.size 2
  assertEq "listContactsRoute output renderRef"
    (contactSchemas.routes[1]!.metadata.outputSchema |>.map (·.renderRef))
    (some "z.array(ContactDtoSchema)")

  -- Heterogeneous multi-router composition (Router Unit + Router HttpTestState)
  let combinedRes := do
    let s ← AppFrame.SDK.RouterSchemas.empty.addRouter contactRouter
    s.addRouter stateRouter
  let combined ←
    match combinedRes with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"FAIL [multiRouterZod]: unexpected error: {err}"
  assertEq "multi-router route count" combined.routes.size 4
  assertEq "multi-router schema names" combined.registry.names
    #["EmailAddress", "CreateContactInput", "ContactDto", "InvalidJsonError", "ValidationError", "ValidationFailedError", "ZodQueryInput", "ZodBodyInput", "ZodOutput", "InvalidQueryError"]

  let ts := combined.emitZodTs
  assertTrue "emitted TS defines EmailAddressSchema" (ts.contains "export const EmailAddressSchema = z.email().brand<\"EmailAddress\">();")
  assertTrue "emitted TS references EmailAddressSchema in CreateContactInputSchema"
    (ts.contains "email: EmailAddressSchema,")
  assertTrue "emitted TS defines ZodOutputSchema" (ts.contains "export const ZodOutputSchema = z.object({")

  -- Duplicate operationId across routers is rejected
  let dupRoute := AppFrame.HTTP.Route.ofHandler (S := Unit) "GET" "/dup"
    (fun _ _ => pure (AppFrame.HTTP.Response.text "ok"))
    |>.withOperationId "createContactRoute"
  let dupRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty |>.addRoute dupRoute
  match AppFrame.SDK.RouterSchemas.empty.addRouter contactRouter >>= (·.addRouter dupRouter) with
  | .error (.duplicateOperationId opId m1 p1 m2 p2) =>
    assertEq "dup opId" opId "createContactRoute"
    assertEq "dup first" (m1, p1) ("POST", "/contacts")
    assertEq "dup second" (m2, p2) ("GET", "/dup")
  | .error err => throw <| IO.userError s!"FAIL [dup opId]: wrong error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [dup opId]: expected duplicateOperationId error"

  -- Schema name conflict across routers is rejected
  let conflictRoute := AppFrame.HTTP.Route.ofHandler (S := Unit) "POST" "/conflict"
    (fun _ _ => pure (AppFrame.HTTP.Response.text "ok"))
    |>.withOperationId "conflictOp"
    |>.withBodySchema (AppFrame.Zod.ZodExpr.named "EmailAddress" .int)
  let conflictRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty |>.addRoute conflictRoute
  match AppFrame.SDK.RouterSchemas.empty.addRouter contactRouter >>= (·.addRouter conflictRouter) with
  | .error (.schemaConflict (.nameConflict name _ _)) =>
    assertEq "router schema conflict name" name "EmailAddress"
  | .error err => throw <| IO.userError s!"FAIL [router conflict]: wrong error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [router conflict]: expected schemaConflict error"

private def testMiddlewareHelpers : IO Unit := do
  let seen ← IO.mkRef ("" : String)
  let withRequestId : AppFrame.HTTP.Middleware HttpTestState (AppFrame.State.WithCtx RequestId HttpTestState) :=
    AppFrame.HTTP.Middleware.provideRequest fun req =>
      { val := req.header "x-request-id" |>.getD "gen-0" }
  let withTraceTag {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    AppFrame.HTTP.Middleware.provide fun state _ =>
      let rid : RequestId := AppFrame.State.FromState.fromState state
      { val := s!"trace-{rid.val}" }
  let recordBefore {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.HTTP.Middleware S S :=
    AppFrame.HTTP.Middleware.before fun state req => do
      let rid : RequestId := AppFrame.State.FromState.fromState state
      seen.set s!"{req.method}:{rid.val}"

  let route := testCtxRoute.route
    |>.withMiddleware recordBefore
    |>.withMiddleware withTraceTag
    |>.withMiddleware withRequestId
    |>.toEndpoint
  let res ← route.handler appState { method := "GET", path := "/http-test-ctx", headers := #[("x-request-id", "r-99")] }
  assertEq "middleware helpers status" res.status 200
  assertEq "middleware helpers body" res.body "http-unit:r-99:trace-r-99"
  assertEq "middleware before side effect" (← seen.get) "GET:r-99"

  -- provideIO and provideExcept
  let withReqIdIO : AppFrame.HTTP.Middleware HttpTestState (AppFrame.State.WithCtx RequestId HttpTestState) :=
    AppFrame.HTTP.Middleware.provideIO fun _ req =>
      pure { val := req.header "x-request-id" |>.getD "io-0" }
  let withTraceExcept {S : Type} :
      AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    AppFrame.HTTP.Middleware.provideExcept fun _ req => do
      match req.header "x-trace" with
      | some t => pure (.ok { val := t })
      | none => pure (.error (AppFrame.HTTP.Response.text "missing x-trace" (status := 400)))
  let exceptRoute := testCtxRoute.route
    |>.withMiddleware withTraceExcept
    |>.withMiddleware withReqIdIO
    |>.toEndpoint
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
  let diRoute := testCtxRoute.route
    |>.withMiddleware (AppFrame.HTTP.Middleware.beforeFn logDi)
    |>.withMiddleware (AppFrame.HTTP.Middleware.provide fun state _ =>
      let rid : RequestId := AppFrame.State.FromState.fromState state
      ({ val := s!"di-{rid.val}" } : TraceTag))
    |>.withMiddleware (AppFrame.HTTP.Middleware.provideRequest fun req =>
      ({ val := req.header "x-request-id" |>.getD "di-0" } : RequestId))
    |>.toEndpoint
  let diRes ← diRoute.handler appState {
    method := "GET"
    path := "/http-test-ctx"
    headers := #[("x-request-id", "d-2")]
  }
  assertEq "Route Middleware.beforeFn status" diRes.status 200
  assertEq "Route Middleware.beforeFn body" diRes.body "http-unit:d-2:di-d-2"
  assertEq "Route Middleware.beforeFn side effect" (← seen.get) "di:GET:d-2:di-d-2"

  -- Router.withMiddleware with Middleware.provideRequest / provide / beforeFn
  let router : AppFrame.HTTP.Router HttpTestState := AppFrame.HTTP.Router.empty
    |>.addRoute testCtxRoute.route
    |>.addRoute testStaticText.route
    |>.withMiddleware (AppFrame.HTTP.Middleware.beforeFn logDi)
    |>.withMiddleware (AppFrame.HTTP.Middleware.provide fun state _ =>
      let rid : RequestId := AppFrame.State.FromState.fromState state
      ({ val := s!"router-{rid.val}" } : TraceTag))
    |>.withMiddleware (AppFrame.HTTP.Middleware.provideRequest fun req =>
      ({ val := req.header "x-request-id" |>.getD "r-0" } : RequestId))
  let endpoints := router.toEndpoints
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

@[http_error notFound 404,
  http_error alreadyExists 409 "An order with this ID already exists",
  http_error unavailable 503]
private inductive TestOrderError where
  | invalidOrder
  | notFound (orderId : String) (hint : Option String := none)
  | alreadyExists (orderId : String) (contact : AppFrame.Primitives.EmailAddress)
  | unavailable
  deriving Repr, BEq, AppFrame.HTTP.HttpError

@[http_error rateLimited 429]
private inductive TestRateLimitError where
  | rateLimited (retryAfterSeconds : Nat)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

@[http_error notFound 404]
private inductive TestCollidingError where
  | notFound
  deriving Repr, BEq, AppFrame.HTTP.HttpError

private inductive TestOverrideError where
  | custom (detail : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

private instance : AppFrame.HTTP.HttpError TestOverrideError where
  toResponse
    | .custom detail =>
      AppFrame.HTTP.HttpError.jsonResponse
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
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Zod.ZodSchema

private structure TestOrderDto where
  orderId : String
  deriving Lean.ToJson, AppFrame.Zod.ZodSchema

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

private def testTypedHttpErrors : IO Unit := do
  -- Derived HttpError: default 400, custom 404 with Option none/some, 409 static message + payload, 503 nullary, 200 ok
  let route : AppFrame.HTTP.Route Unit _ := findOrderRoute.route
  let ep := route.toEndpoint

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

  -- Manual HttpError instance overrides low-priority derived instance
  let overrideEp := overrideErrorRoute.route (S := Unit) |>.toEndpoint
  let overrideRes ← overrideEp.handler () { method := "GET", path := "/orders/override" }
  assertEq "override error status" overrideRes.status 418
  match Lean.Json.parse overrideRes.body with
  | .error err => throw <| IO.userError s!"FAIL [override]: {err}"
  | .ok j =>
    expectField "override error code" j "error" (Lean.Json.str "custom")
    expectField "override message" j "message" (Lean.Json.str "override:teapot")

  -- Sum composition HttpError (E1 ⊕ E2)
  let sumRoute : AppFrame.HTTP.Route Unit _ := sumErrorRoute.route
  let sumEp := sumRoute.toEndpoint
  let sum429 ← sumEp.handler () { method := "POST", path := "/orders/sum", body := "{\"orderId\":\"slow\"}" }
  assertEq "sum error 429 status" sum429.status 429
  match Lean.Json.parse sum429.body with
  | .error err => throw <| IO.userError s!"FAIL [sum 429]: {err}"
  | .ok j =>
    expectField "sum 429 code" j "error" (Lean.Json.str "rateLimited")
    expectField "sum 429 retryAfterSeconds" j "retryAfterSeconds" (Lean.Json.num 30)

  -- Middleware.guardAppError accumulates error specs into RouteMeta.errors
  let rateLimitMw : AppFrame.HTTP.Middleware Unit Unit :=
    AppFrame.HTTP.Middleware.guardAppError fun _ req => do
      if req.header "x-limit" == some "1" then
        return some (TestRateLimitError.rateLimited 15)
      return none
  let guardedRoute := route |>.withMiddleware rateLimitMw
  let guarded429 ← guardedRoute.toHandler () {
    method := "POST"
    path := "/orders/find"
    headers := #[("x-limit", "1")]
    body := "{bad"
  }
  assertEq "guardAppError status" guarded429.status 429
  let errCodes := guardedRoute.metadata.errors.flatMap (fun s => s.variants.map (·.code))
  assertEq "RouteMeta accumulated error codes" errCodes
    #["invalidJson", "validationFailed", "invalidOrder", "notFound", "alreadyExists", "unavailable", "rateLimited"]

  -- RouterSchemas collects error schemas + nested dependencies (EmailAddress, ValidationError)
  let router : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute guardedRoute
  let extracted ←
    match AppFrame.SDK.extractZodSchemas router with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"FAIL [error schemas]: {err}"
  assertEq "error schema registry names" extracted.registry.names
    #["TestOrderRequest", "TestOrderDto", "InvalidJsonError", "ValidationError", "ValidationFailedError", "EmailAddress", "TestOrderError", "TestRateLimitError"]
  let ts := extracted.emitZodTs
  assertTrue "emitted TS has TestOrderErrorSchema"
    (ts.contains "export const TestOrderErrorSchema = z.discriminatedUnion(\"error\", [")
  assertTrue "emitted TS has EmailAddressSchema ref in TestOrderErrorSchema"
    (ts.contains "contact: EmailAddressSchema,")
  assertTrue "emitted TS has ValidationFailedErrorSchema"
    (ts.contains "export const ValidationFailedErrorSchema = z.object({")

  -- Duplicate error code on the same route is rejected by RouterSchemas
  let collidingRoute := route |>.withErrors TestCollidingError
  let collidingRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty |>.addRoute collidingRoute
  match AppFrame.SDK.extractZodSchemas collidingRouter with
  | .error (.duplicateErrorCode code method path) =>
    assertEq "dup error code" code "notFound"
    assertEq "dup error route" (method, path) ("POST", "/orders/find")
  | .error err => throw <| IO.userError s!"FAIL [dup error code]: wrong error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [dup error code]: expected duplicateErrorCode error"

private structure SdkOptQuery where
  search : Option String := none
  deriving AppFrame.Payload

@[http_route get "/sdk/items", http_query_param query]
private def sdkListItems (query : SdkOptQuery) : Array TestOrderDto :=
  let _ := query
  #[]

@[http_route get "/sdk/health", http_not_batchable]
private def sdkHealth : String :=
  "ok"

private def testTsSdkEmission : IO Unit := do
  let rateLimitMw : AppFrame.HTTP.Middleware Unit Unit :=
    AppFrame.HTTP.Middleware.guardAppError fun _ _ => pure (none : Option TestRateLimitError)
  let guardedOrderRoute := (findOrderRoute.route : AppFrame.HTTP.Route Unit _) |>.withMiddleware rateLimitMw
  let fakeBatchRoute : AppFrame.HTTP.Route Unit Unit := {
    method := "POST"
    path := "/api/batch"
    middleware := AppFrame.HTTP.Middleware.id
    handle := fun _ _ => pure (AppFrame.HTTP.Response.text "ok")
    metadata := { operationId := some "batch", batchable := false, transactional := false }
  }
  let router : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute guardedOrderRoute
    |>.addRoute sdkListItems.route
    |>.addRoute sdkHealth.route
    |>.addRoute fakeBatchRoute

  let files ←
    match AppFrame.SDK.emitTsSdk router with
    | .ok f => pure f
    | .error err => throw <| IO.userError s!"FAIL [emitTsSdk]: {err}"

  let ops := files.operationsTs
  -- Built-in batch route is excluded by default
  assertTrue "excludes batch operationId" (!(ops.contains "export function batch("))
  -- Imports only directly referenced schemas/types (EmailAddress is transitive inside TestOrderError)
  assertTrue "imports TestOrderErrorSchema" (ops.contains "  TestOrderErrorSchema,")
  assertTrue "imports type TestOrderError" (ops.contains "  type TestOrderError,")
  assertTrue "does not import transitive EmailAddress" (!(ops.contains "EmailAddress"))
  assertTrue "imports encodeQueryParams" (ops.contains "  encodeQueryParams,")
  assertTrue "imports z for array/string output" (ops.contains "import { z } from \"zod\";")
  -- Body route with errors
  assertTrue "body route signature"
    (ops.contains "export function findOrderRoute(\n  body: TestOrderRequest,\n  options?: OperationOptions,\n): HttpOperation<TestOrderDto, InvalidJsonError | ValidationFailedError | TestOrderError | TestRateLimitError, true, false>")
  assertTrue "body route bodySchema" (ops.contains "    bodySchema: TestOrderRequestSchema,")
  assertTrue "body route errors array"
    (ops.contains "    errors: [InvalidJsonErrorSchema, ValidationFailedErrorSchema, TestOrderErrorSchema, TestRateLimitErrorSchema],")
  -- Optional-only query route has optional query param and Zod-inferred array response
  assertTrue "local array response schema"
    (ops.contains "const sdkListItemsResponseSchema = z.array(TestOrderDtoSchema);")
  assertTrue "optional query route signature"
    (ops.contains "export function sdkListItems(\n  query?: SdkOptQuery,\n  options?: OperationOptions,\n): HttpOperation<z.infer<typeof sdkListItemsResponseSchema>, InvalidQueryError | ValidationFailedError, true, false>")
  assertTrue "optional query encoding"
    (ops.contains "    query: encodeQueryParams(query, SdkOptQuerySchema),")
  assertTrue "array response schema ref"
    (ops.contains "    responseSchema: sdkListItemsResponseSchema,")
  -- Non-batchable route emits batchable: false, transactional: false with Zod-inferred string response
  assertTrue "local string response schema"
    (ops.contains "const sdkHealthResponseSchema = z.string();")
  assertTrue "non-batchable route signature"
    (ops.contains "export function sdkHealth(options?: OperationOptions): HttpOperation<z.infer<typeof sdkHealthResponseSchema>, never, false, false>")
  assertTrue "non-batchable flag" (ops.contains "    batchable: false,")
  -- Index re-exports types and operations
  assertTrue "index exports types" (files.indexTs.contains "export * from \"./types.ts\";")
  assertTrue "index exports operations" (files.indexTs.contains "export * from \"./operations.ts\";")

public def suite : TestSuite := {
  name := "AppFrame.HTTP"
  cases := [
    { name := "staticRoute", run := testStaticRoute },
    { name := "jsonInputAndValidation", run := testJsonInputAndValidation },
    { name := "routeLifecycle", run := testRouteLifecycle },
    { name := "queryParamsAndAttributes", run := testQueryParamsAndAttributes },
    { name := "routeBuilders", run := testRouteBuilders },
    { name := "typedMiddlewareStack", run := testTypedMiddlewareStack },
    { name := "middlewareHelpers", run := testMiddlewareHelpers },
    { name := "middlewareRouteMeta", run := testMiddlewareRouteMeta },
    { name := "routeSchemaDerivation", run := testRouteSchemaDerivation },
    { name := "routerZodExtraction", run := testRouterZodExtraction },
    { name := "typedHttpErrors", run := testTypedHttpErrors },
    { name := "tsSdkEmission", run := testTsSdkEmission }
  ]
}

end AppFrameTests.HTTP
