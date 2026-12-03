module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.Validation.Deriving
import AppFrame.Runner.State
import AppFrame.Runner.HTTPServer
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Runner.HTTPServer

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure HttpTestState where
  label : String
  deriving AppFrame.Runner.State.FromState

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
  let r : AppFrame.Runner.HTTPServer.Route HttpTestState := testStaticText.route
  let res ← r.handler appState { method := "GET", path := "/http-test-static" }
  assertEq "static status" res.status 200
  assertEq "static body" res.body "static-ok"

private def testJsonInputAndValidation : IO Unit := do
  let jsonInputRoute : AppFrame.Runner.HTTPServer.Route HttpTestState := testJsonInput.route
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

private def testRouteExtLifecycle : IO Unit := do
  let routeExt : AppFrame.Runner.HTTPServer.RouteExt HttpTestState TestCreateInput := {
    method := "POST"
    path := "/route-ext-direct"
    beforeValidation := #[fun _ req => do
      if req.header "x-block" == some "1" then
        return (AppFrame.Runner.HTTPServer.Response.text "blocked-before" (status := 401) |> some)
      return none]
    validate := fun _ req k => AppFrame.Runner.HTTPServer.withValidatedJsonBody req k
    afterValidation := #[fun _ _ input => do
      if input.id == "forbidden" then
        return (AppFrame.Runner.HTTPServer.Response.text "blocked-after" (status := 403) |> some)
      return none]
    handle := fun s _ input => pure (AppFrame.Runner.HTTPServer.Response.text s!"ok:{s.label}:{input.id}")
  }
  let extServer := AppFrame.Runner.HTTPServer.Server.withState appState |>.addRouteExt routeExt
  let some tr := extServer.routes[0]?
    | throw <| IO.userError "FAIL [RouteExt]: expected 1 route in extServer"
  let trBefore ← tr.handler appState { method := "POST", path := "/route-ext-direct", headers := #[("x-block", "1")], body := "{bad" }
  assertEq "RouteExt beforeValidation status" trBefore.status 401
  assertEq "RouteExt beforeValidation body" trBefore.body "blocked-before"
  let trValErr ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"\",\"content\":\"x\"}" }
  assertEq "RouteExt validate status" trValErr.status 422
  let trAfter ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"forbidden\",\"content\":\"x\"}" }
  assertEq "RouteExt afterValidation status" trAfter.status 403
  assertEq "RouteExt afterValidation body" trAfter.body "blocked-after"
  let trOk ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"ok-1\",\"content\":\"x\"}" }
  assertEq "RouteExt handle status" trOk.status 200
  assertEq "RouteExt handle body" trOk.body "ok:http-unit:ok-1"

private def testQueryParamsAndAttributes : IO Unit := do
  let qReq : AppFrame.Runner.HTTPServer.Request := {
    method := "GET"
    path := "/q"
    query := "a=hello+world&b=foo%20bar%3Dbaz&utf8=%C3%A4"
  }
  assertEq "queryParam a" (qReq.queryParam "a") (some "hello world")
  assertEq "queryParam b" (qReq.queryParam "b") (some "foo bar=baz")
  assertEq "queryParam utf8" (qReq.queryParam "utf8") (some "ä")
  assertEq "queryParam missing" (qReq.queryParam "missing") none

  let queryRoute : AppFrame.Runner.HTTPServer.Route HttpTestState := testQueryInput.route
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

  let queryRevRoute : AppFrame.Runner.HTTPServer.Route HttpTestState := testQueryReversed.route
  let queryRevRes ← queryRevRoute.handler appState {
    method := "GET"
    path := "/http-test-query-reversed"
    query := "q=ok"
  }
  assertEq "http query reversed status" queryRevRes.status 200
  assertEq "http query reversed body" queryRevRes.body "\"query-rev:ok\""

  let queryAndBodyRoute : AppFrame.Runner.HTTPServer.Route HttpTestState := testQueryAndBody.route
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

  let textBodyRoute : AppFrame.Runner.HTTPServer.Route HttpTestState := testTextBody.route
  let textBodyRes ← textBodyRoute.handler appState {
    method := "POST"
    path := "/http-test-text-body"
    body := "{\"id\":\"t1\",\"content\":\"hello\"}"
  }
  assertEq "http text body status" textBodyRes.status 200
  assertEq "http text body" textBodyRes.body "text-body:t1:hello"

private def testRouteExtBuilders : IO Unit := do
  let plainTextExt : AppFrame.Runner.HTTPServer.RouteExt HttpTestState Unit :=
    AppFrame.Runner.HTTPServer.RouteExt.text "GET" "/plain-text" ("plain-ok" : String)
  let plainTextRes ← plainTextExt.toHandler appState { method := "GET", path := "/plain-text" }
  assertEq "RouteExt.text 0-arg status" plainTextRes.status 200
  assertEq "RouteExt.text 0-arg body" plainTextRes.body "plain-ok"

  let plainJsonExt : AppFrame.Runner.HTTPServer.RouteExt HttpTestState TestCreateInput :=
    AppFrame.Runner.HTTPServer.RouteExt.json "POST" "/plain-json" (fun (input : TestCreateInput) => s!"plain:{input.id}")
      |>.withAfterValidation fun _ _ input =>
        if input.id == "denied" then
          AppFrame.Runner.HTTPServer.Response.text "denied" (status := 403) |> some |> pure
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

  let plainQueryBodyExt : AppFrame.Runner.HTTPServer.RouteExt HttpTestState (TestQueryInput × TestCreateInput) :=
    AppFrame.Runner.HTTPServer.RouteExt.json "POST" "/plain-qb"
      (fun (q : AppFrame.Runner.HTTPServer.Query TestQueryInput) (b : AppFrame.Runner.HTTPServer.Body TestCreateInput) =>
        s!"{q.val.q}:{b.val.id}")
  let plainQbRes ← plainQueryBodyExt.toHandler appState {
    method := "POST"
    path := "/plain-qb"
    query := "q=hello"
    body := "{\"id\":\"b2\",\"content\":\"ok\"}"
  }
  assertEq "RouteExt.json Query+Body status" plainQbRes.status 200
  assertEq "RouteExt.json Query+Body body" plainQbRes.body "\"hello:b2\""

public def suite : TestSuite := {
  name := "AppFrame.Runner.HTTPServer"
  cases := [
    { name := "staticRoute", run := testStaticRoute },
    { name := "jsonInputAndValidation", run := testJsonInputAndValidation },
    { name := "routeExtLifecycle", run := testRouteExtLifecycle },
    { name := "queryParamsAndAttributes", run := testQueryParamsAndAttributes },
    { name := "routeExtBuilders", run := testRouteExtBuilders }
  ]
}

end AppFrameTests.Runner.HTTPServer
