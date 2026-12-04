module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.Validation.Deriving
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
  let r : AppFrame.HTTP.Route HttpTestState := testStaticText.route
  let res ← r.handler appState { method := "GET", path := "/http-test-static" }
  assertEq "static status" res.status 200
  assertEq "static body" res.body "static-ok"

private def testJsonInputAndValidation : IO Unit := do
  let jsonInputRoute : AppFrame.HTTP.Route HttpTestState := testJsonInput.route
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
    expectField "http json syntax 400" j "error" (Lean.Json.str "invalid_json")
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
    expectField "http json shape 400" j "error" (Lean.Json.str "invalid_json")

  let jsonValErrRes ← jsonInputRoute.handler appState {
    method := "POST"
    path := "/http-test-json-input"
    body := "{\"id\": \"\", \"content\": \"   \"}"
  }
  assertEq "http json validation 422" jsonValErrRes.status 422
  match Lean.Json.parse jsonValErrRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http json validation 422]: invalid JSON '{jsonValErrRes.body}': {err}"
  | .ok j =>
    expectField "http json validation 422" j "error" (Lean.Json.str "validation_failed")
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

private def testRouteExtLifecycle : IO Unit := do
  let addHeaderMw : AppFrame.HTTP.Middleware HttpTestState HttpTestState := fun next state req => do
    let res ← next state req
    return res.withHeader "x-mw" "applied"
  let blockMw : AppFrame.HTTP.Middleware HttpTestState HttpTestState := AppFrame.HTTP.Middleware.guard fun _ req => do
    if req.header "x-block" == some "1" then
      return (AppFrame.HTTP.Response.text "blocked-before" (status := 401) |> some)
    return none
  let validateMw := AppFrame.HTTP.RouteExt.validateCps (S := HttpTestState) (I := TestCreateInput)
    fun _ req k => AppFrame.HTTP.withValidatedJsonBody req k
  let afterMw :
      AppFrame.HTTP.Middleware
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState)
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState) :=
    fun next w req => do
      if w.ctx.val.id == "forbidden" then
        return AppFrame.HTTP.Response.text "blocked-after" (status := 403)
      let res ← next w req
      return res.withHeader "x-validated-id" w.ctx.val.id
  let baseRouteExt : AppFrame.HTTP.RouteExt HttpTestState
      (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState) := {
    method := "POST"
    path := "/route-ext-direct"
    middleware := addHeaderMw |>.andThen blockMw |>.andThen validateMw
    handle := fun w _ => pure (AppFrame.HTTP.Response.text s!"ok:{w.inner.label}:{w.ctx.val.id}")
  }
  let routeExt := baseRouteExt |>.withAfterValidation afterMw
  let extServer := AppFrame.HTTP.Server.withState appState
    |>.addRouteExt routeExt
    |>.use (fun next state req => do
      let res ← next state req
      return res.withHeader "x-server-mw" "yes")
  let some tr := extServer.routes[0]?
    | throw <| IO.userError "FAIL [RouteExt]: expected 1 route in extServer"
  let trBefore ← tr.handler appState { method := "POST", path := "/route-ext-direct", headers := #[("x-block", "1")], body := "{bad" }
  assertEq "RouteExt middleware block status" trBefore.status 401
  assertEq "RouteExt middleware block body" trBefore.body "blocked-before"
  assertEq "RouteExt outer middleware header on short-circuit" (trBefore.headers.find? (·.1 == "x-mw") |>.map (·.2)) (some "applied")
  assertEq "RouteExt server.use header on short-circuit" (trBefore.headers.find? (·.1 == "x-server-mw") |>.map (·.2)) (some "yes")
  let trValErr ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"\",\"content\":\"x\"}" }
  assertEq "RouteExt validate status" trValErr.status 422
  let trAfter ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"forbidden\",\"content\":\"x\"}" }
  assertEq "RouteExt afterValidation status" trAfter.status 403
  assertEq "RouteExt afterValidation body" trAfter.body "blocked-after"
  let trOk ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"ok-1\",\"content\":\"x\"}" }
  assertEq "RouteExt handle status" trOk.status 200
  assertEq "RouteExt handle body" trOk.body "ok:http-unit:ok-1"
  assertEq "RouteExt handle header" (trOk.headers.find? (·.1 == "x-mw") |>.map (·.2)) (some "applied")
  assertEq "RouteExt afterValidation response header" (trOk.headers.find? (·.1 == "x-validated-id") |>.map (·.2)) (some "ok-1")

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

  let queryRoute : AppFrame.HTTP.Route HttpTestState := testQueryInput.route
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
  | .ok j => expectField "http query missing 400" j "error" (Lean.Json.str "invalid_query")

  let queryValErrRes ← queryRoute.handler appState {
    method := "GET"
    path := "/http-test-query-input"
    query := "q=%20%20"
  }
  assertEq "http query validation 422" queryValErrRes.status 422
  match Lean.Json.parse queryValErrRes.body with
  | .error err => throw <| IO.userError s!"FAIL [http query validation 422]: invalid JSON '{queryValErrRes.body}': {err}"
  | .ok j => expectField "http query validation 422" j "error" (Lean.Json.str "validation_failed")

  let queryRevRoute : AppFrame.HTTP.Route HttpTestState := testQueryReversed.route
  let queryRevRes ← queryRevRoute.handler appState {
    method := "GET"
    path := "/http-test-query-reversed"
    query := "q=ok"
  }
  assertEq "http query reversed status" queryRevRes.status 200
  assertEq "http query reversed body" queryRevRes.body "\"query-rev:ok\""

  let queryAndBodyRoute : AppFrame.HTTP.Route HttpTestState := testQueryAndBody.route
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

  let textBodyRoute : AppFrame.HTTP.Route HttpTestState := testTextBody.route
  let textBodyRes ← textBodyRoute.handler appState {
    method := "POST"
    path := "/http-test-text-body"
    body := "{\"id\":\"t1\",\"content\":\"hello\"}"
  }
  assertEq "http text body status" textBodyRes.status 200
  assertEq "http text body" textBodyRes.body "text-body:t1:hello"

private def testRouteExtBuilders : IO Unit := do
  let plainTextExt : AppFrame.HTTP.RouteExt HttpTestState (AppFrame.State.WithCtx (AppFrame.HTTP.Validated Unit) HttpTestState) :=
    AppFrame.HTTP.RouteExt.text "GET" "/plain-text" ("plain-ok" : String)
  let plainTextRes ← plainTextExt.toHandler appState { method := "GET", path := "/plain-text" }
  assertEq "RouteExt.text 0-arg status" plainTextRes.status 200
  assertEq "RouteExt.text 0-arg body" plainTextRes.body "plain-ok"

  let plainJsonExt : AppFrame.HTTP.RouteExt HttpTestState (AppFrame.State.WithCtx (AppFrame.HTTP.Validated TestCreateInput) HttpTestState) :=
    AppFrame.HTTP.RouteExt.json "POST" "/plain-json" (fun (input : TestCreateInput) => s!"plain:{input.id}")
      |>.withAfterValidationGuard fun _ _ input =>
        if input.id == "denied" then
          AppFrame.HTTP.Response.text "denied" (status := 403) |> some |> pure
        else
          pure none
  let plainJsonDenied ← plainJsonExt.toHandler appState {
    method := "POST"
    path := "/plain-json"
    body := "{\"id\":\"denied\",\"content\":\"x\"}"
  }
  assertEq "RouteExt.json afterValidation status" plainJsonDenied.status 403
  assertEq "RouteExt.json afterValidation body" plainJsonDenied.body "denied"

  let plainJsonOk ← plainJsonExt.toHandler appState {
    method := "POST"
    path := "/plain-json"
    body := "{\"id\":\"p1\",\"content\":\"x\"}"
  }
  assertEq "RouteExt.json ok status" plainJsonOk.status 200
  assertEq "RouteExt.json ok body" plainJsonOk.body "\"plain:p1\""

  let plainQueryBodyExt : AppFrame.HTTP.RouteExt HttpTestState
      (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (TestQueryInput × TestCreateInput)) HttpTestState) :=
    AppFrame.HTTP.RouteExt.json "POST" "/plain-qb"
      (fun (q : AppFrame.HTTP.Query TestQueryInput) (b : AppFrame.HTTP.Body TestCreateInput) =>
        s!"{q.val.q}:{b.val.id}")
  let plainQbRes ← plainQueryBodyExt.toHandler appState {
    method := "POST"
    path := "/plain-qb"
    query := "q=hello"
    body := "{\"id\":\"b2\",\"content\":\"ok\"}"
  }
  assertEq "RouteExt.json Query+Body status" plainQbRes.status 200
  assertEq "RouteExt.json Query+Body body" plainQbRes.body "\"hello:b2\""

private def testTypedMiddlewareStack : IO Unit := do
  let withRequestId {S : Type} : AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx RequestId S) :=
    fun next state req => do
      let rid : RequestId := { val := req.header "x-request-id" |>.getD "gen-0" }
      let res ← next { ctx := rid, inner := state } req
      return res.withHeader "x-request-id" rid.val
  let withTraceTag {S : Type} [AppFrame.State.FromState S RequestId] :
      AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx TraceTag S) :=
    fun next state req => do
      let rid : RequestId := AppFrame.State.FromState.fromState state
      next { ctx := { val := s!"trace-{rid.val}" }, inner := state } req
  let stack := withRequestId |>.andThen withTraceTag
  let server := AppFrame.HTTP.Server.withState appState
    |>.scope stack (AppFrame.HTTP.Router.empty |>.addRoute testCtxRoute.route)
  let some route := server.routes[0]?
    | throw <| IO.userError "FAIL [typedMiddlewareStack]: expected 1 route"
  let res ← route.handler appState { method := "GET", path := "/http-test-ctx", headers := #[("x-request-id", "req-42")] }
  assertEq "typed middleware stack status" res.status 200
  assertEq "typed middleware stack body" res.body "http-unit:req-42:trace-req-42"
  assertEq "typed middleware stack response header"
    (res.headers.find? (·.1 == "x-request-id") |>.map (·.2)) (some "req-42")

public def suite : TestSuite := {
  name := "AppFrame.HTTP"
  cases := [
    { name := "staticRoute", run := testStaticRoute },
    { name := "jsonInputAndValidation", run := testJsonInputAndValidation },
    { name := "routeExtLifecycle", run := testRouteExtLifecycle },
    { name := "queryParamsAndAttributes", run := testQueryParamsAndAttributes },
    { name := "routeExtBuilders", run := testRouteExtBuilders },
    { name := "typedMiddlewareStack", run := testTypedMiddlewareStack }
  ]
}

end AppFrameTests.HTTP
