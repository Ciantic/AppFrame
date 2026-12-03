module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.Runner.State
import AppFrame.Runner.HTTPServer
public import AppFrame.Runner.SQLx
import AppFrame.Runner.Batching
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Runner.Batching

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure TestBatchState where
  db : AppFrame.Runner.SQLx.Pool
  tx : AppFrame.Runner.SQLx.TxNestable
  deriving AppFrame.Runner.State.FromState, AppFrame.Runner.State.WithTxState

private structure TestQueryInput where
  q : String
  tag : Option String := none
  deriving Lean.FromJson

private instance : AppFrame.Validation.Validatable TestQueryInput where
  validate x :=
    TestQueryInput.mk
      <$> AppFrame.Validation.field "q" (AppFrame.Validation.trimmedNonEmpty x.q)
      <*> pure x.tag

private structure BatchItemInput where
  id : Int
  label : String
  deriving Lean.FromJson

private instance : AppFrame.Validation.Validatable BatchItemInput where
  validate x :=
    BatchItemInput.mk
      <$> pure x.id
      <*> AppFrame.Validation.field "label" (AppFrame.Validation.trimmedNonEmpty x.label)

private structure BatchEchoOutput where
  auth : String
  q : String
  label : String
  deriving Lean.ToJson

@[http_route text get "/batch-test-static"]
private def batchStaticText : String :=
  "static-ok"

@[http_route text get "/batch-test-db-text"]
private def batchDbText (pool : AppFrame.Runner.SQLx.Pool) : IO String := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  return Lean.toJson rows |>.compress

@[http_route post "/batch/insert"]
private def batchTxInsert (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  return s!"inserted:{input.id}"

@[http_route post "/batch/insert-custom", http_operation_id "customInsert"]
private def batchTxInsertCustom (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  return s!"custom:{input.id}"

@[http_route get "/batch/not-batchable", http_not_batchable]
private def batchNotBatchable : String :=
  "no-batch"

@[http_route post "/batch/not-transactional", http_not_transactional]
private def batchNotTransactional (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let rows ← tx.query "SELECT 1 AS ok"
  return Lean.toJson rows |>.compress

@[http_route post "/batch/pool-and-tx"]
private def batchPoolAndTx (_pool : AppFrame.Runner.SQLx.Pool) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let rows ← tx.query "SELECT 1 AS ok"
  return Lean.toJson rows |>.compress

@[http_route post "/batch/echo", http_query_param query, http_body_param body]
private def batchEcho (req : AppFrame.Runner.HTTPServer.Request) (query : TestQueryInput) (body : BatchItemInput) : BatchEchoOutput :=
  { auth := req.header "authorization" |>.getD ""
    q := query.q
    label := body.label }

@[http_route post "/batch/inner-tx"]
private def batchInnerTx (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String :=
  tx.withTx fun inner => do
    let _ ← inner.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
      #[.int32 (Int32.ofInt input.id), .text input.label]
    return s!"inner:{input.id}"

@[http_route post "/batch/throw"]
private def batchThrow (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  throw <| IO.userError "boom-in-tx"

private def mkBatchedServer (pool : AppFrame.Runner.SQLx.Pool) :
    IO (TestBatchState × AppFrame.Runner.HTTPServer.Route TestBatchState) := do
  let rFail400 : AppFrame.Runner.HTTPServer.Route TestBatchState :=
    { method := "POST"
      path := "/batch/fail400"
      operationId := some "batchFail400"
      batchable := true
      transactional := true
      handler := fun _ _ => pure (AppFrame.Runner.HTTPServer.Response.text "bad-400" (status := 400)) }

  let batchInitState : TestBatchState := { db := pool, tx := AppFrame.Runner.SQLx.TxNestable.fromPool pool }
  let batchedServer ← AppFrame.Runner.HTTPServer.Server.withState batchInitState
    |>.addRoute (batchStaticText.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchDbText.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchTxInsert.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchTxInsertCustom.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchNotBatchable.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchNotTransactional.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchPoolAndTx.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchEcho.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchInnerTx.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute (batchThrow.route : AppFrame.Runner.HTTPServer.Route TestBatchState)
    |>.addRoute rFail400
    |>.withBatching "/$batch" { maxOperations := 10, maxTransactionDepth := 3 }

  let some batchRoute := batchedServer.routes.find? (fun r => r.path == "/$batch")
    | throw <| IO.userError "FAIL [withBatching]: missing /$batch route"
  return (batchInitState, batchRoute)

private def ensureBatchTable (pool : AppFrame.Runner.SQLx.Pool) : IO Unit := do
  let _ ← pool.execute "CREATE TABLE IF NOT EXISTS batch_test (id INT4 PRIMARY KEY, label TEXT NOT NULL)"
  let _ ← pool.execute "DELETE FROM batch_test"

private def testRouteMetadataAndDupRejection (pool : AppFrame.Runner.SQLx.Pool) : IO Unit := do
  let rStatic : AppFrame.Runner.HTTPServer.Route TestBatchState := batchStaticText.route
  let rPoolOnly : AppFrame.Runner.HTTPServer.Route TestBatchState := batchDbText.route
  let rTxOnly : AppFrame.Runner.HTTPServer.Route TestBatchState := batchTxInsert.route
  let rCustomOp : AppFrame.Runner.HTTPServer.Route TestBatchState := batchTxInsertCustom.route
  let rNoBatch : AppFrame.Runner.HTTPServer.Route TestBatchState := batchNotBatchable.route
  let rNoTx : AppFrame.Runner.HTTPServer.Route TestBatchState := batchNotTransactional.route
  let rPoolAndTx : AppFrame.Runner.HTTPServer.Route TestBatchState := batchPoolAndTx.route

  assertTrue "route meta static" (rStatic.operationId == some "batchStaticText" && rStatic.batchable && !rStatic.transactional)
  assertTrue "route meta poolOnly" (!rPoolOnly.transactional)
  assertTrue "route meta txOnly" (rTxOnly.transactional && rTxOnly.operationId == some "batchTxInsert")
  assertTrue "route meta customOp" (rCustomOp.operationId == some "customInsert" && rCustomOp.transactional)
  assertTrue "route meta noBatch" (!rNoBatch.batchable)
  assertTrue "route meta noTx" (!rNoTx.transactional)
  assertTrue "route meta poolAndTx" (!rPoolAndTx.transactional)

  let dupServer := AppFrame.Runner.HTTPServer.Server.withState ({ db := pool, tx := AppFrame.Runner.SQLx.TxNestable.fromPool pool } : TestBatchState)
    |>.addRoute rTxOnly
    |>.addRoute (rStatic.withOperationId "batchTxInsert")
  assertThrows "batch dup operationId" (dupServer.withBatching "/api/batch")

  let (_, batchRoute) ← mkBatchedServer pool
  assertTrue "/$batch metadata" (!batchRoute.batchable && !batchRoute.transactional && batchRoute.operationId == some "batch")

private def testValidationAndForwarding (pool : AppFrame.Runner.SQLx.Pool) : IO Unit := do
  let (batchInitState, batchRoute) ← mkBatchedServer pool
  let callBatch (body : String) (headers : Array AppFrame.Runner.HTTPServer.Header := #[]) :=
    batchRoute.handler batchInitState {
      method := "POST"
      path := "/$batch"
      headers
      body
    }

  for (label, payload) in [
    ("empty", "[]"),
    ("dup-id", "[{\"id\":\"d\",\"operationId\":\"batchStaticText\"},{\"id\":\"d\",\"operationId\":\"batchStaticText\"}]"),
    ("unknown-op", "[{\"operationId\":\"doesNotExist\"}]"),
    ("not-batchable", "[{\"operationId\":\"batchNotBatchable\"}]"),
    ("recursive-batch", "[{\"operationId\":\"batch\"}]"),
    ("non-tx-in-tx", "[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchStaticText\"}]}]"),
    ("not-tx-attr-in-tx", "[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchNotTransactional\"}]}]"),
    ("pool-and-tx-in-tx", "[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchPoolAndTx\"}]}]"),
    ("empty-tx", "[{\"kind\":\"transaction\",\"operations\":[]}]"),
    ("depth-exceeded", "[{\"kind\":\"transaction\",\"operations\":[{\"kind\":\"transaction\",\"operations\":[{\"kind\":\"transaction\",\"operations\":[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchTxInsert\",\"body\":{\"id\":1,\"label\":\"x\"}}]}]}]}]}]"),
    ("max-ops-exceeded", "[{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"},{\"operationId\":\"batchStaticText\"}]")
  ] do
    let res ← callBatch payload
    if res.status != 400 then
      throw <| IO.userError s!"FAIL [batch validation {label}]: expected 400, got {res.status}: {res.body}"

  let echoRes ← callBatch
    "[{\"id\":\"e1\",\"operationId\":\"batchEcho\",\"query\":\"?q=hi\",\"body\":{\"id\":1,\"label\":\"ok\"}}]"
    #[("authorization", "Bearer tok-123"), ("host", "evil.example")]
  assertEq "batch echo status" echoRes.status 200
  match Lean.Json.parse echoRes.body with
  | .ok (.arr #[item0]) =>
    let b ← match item0.getObjVal? "body" with | .ok b => pure b | .error e => throw <| IO.userError e
    expectField "batch echo auth" b "auth" (Lean.Json.str "Bearer tok-123")
    expectField "batch echo q" b "q" (Lean.Json.str "hi")
    expectField "batch echo label" b "label" (Lean.Json.str "ok")
  | _ => throw <| IO.userError s!"FAIL [batch echo parse]: {echoRes.body}"

private def testCommitAndRollback (pool : AppFrame.Runner.SQLx.Pool) : IO Unit := do
  ensureBatchTable pool
  let (batchInitState, batchRoute) ← mkBatchedServer pool
  let callBatch (body : String) :=
    batchRoute.handler batchInitState { method := "POST", path := "/$batch", body }

  let commitPayload := "[
    {\"id\":\"s1\",\"operationId\":\"batchStaticText\"},
    {\"id\":\"tx1\",\"kind\":\"transaction\",\"operations\":[
      {\"id\":\"i1\",\"operationId\":\"batchTxInsert\",\"body\":{\"id\":1,\"label\":\"one\"}},
      {\"id\":\"i2\",\"operationId\":\"customInsert\",\"body\":{\"id\":2,\"label\":\"two\"}},
      {\"id\":\"i3\",\"operationId\":\"batchInnerTx\",\"body\":{\"id\":3,\"label\":\"three\"}}
    ]}
  ]"
  let commitRes ← callBatch commitPayload
  assertEq "batch commit status" commitRes.status 200
  match Lean.Json.parse commitRes.body with
  | .ok (.arr #[rS1, rTx1]) =>
    expectField "batch commit s1" rS1 "status" (Lean.toJson (200 : Int))
    expectField "batch commit tx1" rTx1 "committed" (Lean.Json.bool true)
  | _ => throw <| IO.userError s!"FAIL [batch commit parse]: {commitRes.body}"
  let committedRows ← pool.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch commit rows" committedRows.size 3

  let _ ← pool.execute "DELETE FROM batch_test"
  let rollbackPayload := "[
    {\"id\":\"tx-fail-400\",\"kind\":\"transaction\",\"operations\":[
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":10,\"label\":\"rolled-back-400\"}},
      {\"operationId\":\"batchFail400\"},
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":11,\"label\":\"never-runs\"}}
    ]},
    {\"id\":\"tx-fail-ex\",\"kind\":\"transaction\",\"operations\":[
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":12,\"label\":\"rolled-back-ex\"}},
      {\"operationId\":\"batchThrow\",\"body\":{\"id\":13,\"label\":\"throws\"}}
    ]},
    {\"id\":\"kept\",\"operationId\":\"batchTxInsert\",\"body\":{\"id\":14,\"label\":\"kept\"}}
  ]"
  let rbRes ← callBatch rollbackPayload
  assertEq "batch rollback status" rbRes.status 200
  match Lean.Json.parse rbRes.body with
  | .ok (.arr #[rFail400, rFailEx, rKept]) =>
    expectField "batch rb 400" rFail400 "committed" (Lean.Json.bool false)
    expectField "batch rb ex" rFailEx "committed" (Lean.Json.bool false)
    expectField "batch rb kept" rKept "status" (Lean.toJson (200 : Int))
  | _ => throw <| IO.userError s!"FAIL [batch rollback parse]: {rbRes.body}"
  let rbRows ← pool.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch rb rows" rbRows.size 1
  expectCol "batch rb row 0" rbRows[0]! "id" (14 : Int32)

private def testNestedSavepointRollback (pool : AppFrame.Runner.SQLx.Pool) : IO Unit := do
  ensureBatchTable pool
  let (batchInitState, batchRoute) ← mkBatchedServer pool
  let callBatch (body : String) :=
    batchRoute.handler batchInitState { method := "POST", path := "/$batch", body }

  let nestedDefaultPayload := "[
    {\"id\":\"outer\",\"kind\":\"transaction\",\"operations\":[
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":20,\"label\":\"outer\"}},
      {\"id\":\"inner-sp\",\"kind\":\"transaction\",\"operations\":[
        {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":21,\"label\":\"inner-rb\"}},
        {\"operationId\":\"batchFail400\"}
      ]},
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":22,\"label\":\"outer-after\"}}
    ]}
  ]"
  let nestedDefRes ← callBatch nestedDefaultPayload
  assertEq "batch nested default status" nestedDefRes.status 200
  match Lean.Json.parse nestedDefRes.body with
  | .ok (.arr #[outerRes]) =>
    expectField "batch nested outer" outerRes "committed" (Lean.Json.bool true)
  | _ => throw <| IO.userError s!"FAIL [batch nested default parse]: {nestedDefRes.body}"
  let nestedRows ← pool.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch nested default rows" nestedRows.size 2
  expectCol "batch nested row 0" nestedRows[0]! "id" (20 : Int32)
  expectCol "batch nested row 1" nestedRows[1]! "id" (22 : Int32)

  let _ ← pool.execute "DELETE FROM batch_test"
  let nestedAbortPayload := "[
    {\"id\":\"outer\",\"kind\":\"transaction\",\"operations\":[
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":30,\"label\":\"outer-rb\"}},
      {\"id\":\"inner-abort\",\"kind\":\"transaction\",\"abortParentOnFailure\":true,\"operations\":[
        {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":31,\"label\":\"inner-rb\"}},
        {\"operationId\":\"batchFail400\"}
      ]},
      {\"operationId\":\"batchTxInsert\",\"body\":{\"id\":32,\"label\":\"never-runs\"}}
    ]}
  ]"
  let nestedAbortRes ← callBatch nestedAbortPayload
  assertEq "batch nested abort status" nestedAbortRes.status 200
  match Lean.Json.parse nestedAbortRes.body with
  | .ok (.arr #[outerRes]) =>
    expectField "batch nested abort outer" outerRes "committed" (Lean.Json.bool false)
  | _ => throw <| IO.userError s!"FAIL [batch nested abort parse]: {nestedAbortRes.body}"
  let nestedAbortRows ← pool.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch nested abort rows" nestedAbortRows.size 0

public def dbSuite (pool : AppFrame.Runner.SQLx.Pool) : TestSuite := {
  name := "AppFrame.Runner.Batching"
  isDb := true
  cases := [
    { name := "routeMetadataAndDupRejection", run := testRouteMetadataAndDupRejection pool },
    { name := "validationAndForwarding", run := testValidationAndForwarding pool },
    { name := "commitAndRollback", run := testCommitAndRollback pool },
    { name := "nestedSavepointRollback", run := testNestedSavepointRollback pool }
  ]
}

end AppFrameTests.Runner.Batching
