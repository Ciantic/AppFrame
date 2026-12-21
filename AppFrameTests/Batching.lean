module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
public import AppFrame.Postgres
import AppFrame.Batching
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Batching

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure TestBatchState where
  db : AppFrame.Db .postgres
  deriving AppFrame.State.Stateful

private instance : AppFrame.DatabaseState TestBatchState := .single (b := .postgres) _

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
private def batchDbText (db : AppFrame.Db .postgres) : IO String := do
  let rows ← db.query "SELECT current_schema()::text AS schema"
  return Lean.toJson rows |>.compress

@[http_route post "/batch/insert"]
private def batchTxInsert (input : BatchItemInput) (db : AppFrame.Db .postgres) : IO String := do
  let _ ← db.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  return s!"inserted:{input.id}"

@[http_route post "/batch/insert-custom", operation_id "customInsert"]
private def batchTxInsertCustom (input : BatchItemInput) (db : AppFrame.Db .postgres) : IO String := do
  let _ ← db.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  return s!"custom:{input.id}"

@[http_route get "/batch/not-batchable", not_batchable]
private def batchNotBatchable : String :=
  "no-batch"

@[http_route post "/batch/not-transactional", not_transactional]
private def batchNotTransactional (db : AppFrame.Db .postgres) : IO String := do
  let rows ← db.query "SELECT 1 AS ok"
  return Lean.toJson rows |>.compress

@[http_route post "/batch/echo", query_param query, body_param body]
private def batchEcho (req : AppFrame.Api.Request) (query : TestQueryInput) (body : BatchItemInput) : BatchEchoOutput :=
  { auth := req.meta "authorization" |>.getD ""
    q := query.q
    label := body.label }

@[api_route]
private def batchApiOnly (input : BatchItemInput) (db : AppFrame.Db .postgres) : IO String := do
  let _ ← db.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  return s!"api-only:{input.id}"

@[http_route post "/batch/inner-tx"]
private def batchInnerTx (input : BatchItemInput) (db : AppFrame.Db .postgres) : IO String :=
  db.withTx fun inner => do
    let _ ← inner.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
      #[.int32 (Int32.ofInt input.id), .text input.label]
    return s!"inner:{input.id}"

@[http_route post "/batch/throw"]
private def batchThrow (input : BatchItemInput) (db : AppFrame.Db .postgres) : IO String := do
  let _ ← db.execute "INSERT INTO batch_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  throw <| IO.userError "boom-in-tx"

private def mkBatchedRouter (db : AppFrame.Db .postgres) :
    IO (TestBatchState × AppFrame.Api.Route TestBatchState TestBatchState) := do
  let rFail400 : AppFrame.Api.Route TestBatchState TestBatchState :=
    { operationId := "batchFail400"
      http? := some { method := "POST", path := "/batch/fail400" }
      middleware := AppFrame.Api.Middleware.id
      handle := fun _ _ => pure (AppFrame.Api.Response.text "bad-400" (status := 400))
      metadata := {
        batchable := true
        transactional := true
      } }

  let batchInitState : TestBatchState := { db := db }
  let batchedRouter ← (AppFrame.Api.Router.empty : AppFrame.Api.Router TestBatchState)
    |>.addRoute batchStaticText.route
    |>.addRoute batchDbText.route
    |>.addRoute batchTxInsert.route
    |>.addRoute batchTxInsertCustom.route
    |>.addRoute batchNotBatchable.route
    |>.addRoute batchNotTransactional.route
    |>.addRoute batchEcho.route
    |>.addRoute batchApiOnly.route
    |>.addRoute batchInnerTx.route
    |>.addRoute batchThrow.route
    |>.addRoute rFail400
    |>.withBatching "/$batch" { maxOperations := 10, maxTransactionDepth := 3 }

  let some batchRoute := batchedRouter.routes.find? (fun r => r.operationId == "batch")
    | throw <| IO.userError "FAIL [withBatching]: missing /$batch route"
  return (batchInitState, batchRoute)

private def ensureBatchTable (db : AppFrame.Db .postgres) : IO Unit := do
  let _ ← db.execute "DROP TABLE IF EXISTS batch_test"
  let _ ← db.execute "CREATE TABLE batch_test (id BIGINT PRIMARY KEY, label TEXT NOT NULL)"

@[test db postgres "Route metadata and dup rejection."]
public def testRouteMetadataAndDupRejection (db : AppFrame.Db .postgres) : IO Unit := do
  let rStatic := batchStaticText.route (S := TestBatchState)
  let rDbOnly := batchDbText.route (S := TestBatchState)
  let rTxOnly := batchTxInsert.route (S := TestBatchState)
  let rCustomOp := batchTxInsertCustom.route (S := TestBatchState)
  let rNoBatch := batchNotBatchable.route (S := TestBatchState)
  let rNoTx := batchNotTransactional.route (S := TestBatchState)

  assertTrue "route meta static" (rStatic.operationId == "batchStaticText" && rStatic.metadata.batchable && !rStatic.metadata.transactional)
  assertTrue "route meta dbOnly" (rDbOnly.metadata.transactional)
  assertTrue "route meta txOnly" (rTxOnly.metadata.transactional && rTxOnly.operationId == "batchTxInsert")
  assertTrue "route meta customOp" (rCustomOp.operationId == "customInsert" && rCustomOp.metadata.transactional)
  assertTrue "route meta noBatch" (!rNoBatch.metadata.batchable)
  assertTrue "route meta noTx" (!rNoTx.metadata.transactional)

  let dupRouter := (AppFrame.Api.Router.empty : AppFrame.Api.Router TestBatchState)
    |>.addRoute rTxOnly
    |>.addRoute (rStatic.withOperationId "batchTxInsert")
  assertThrows "batch dup operationId" (dupRouter.withBatching "/api/batch")

  let (_, batchRoute) ← mkBatchedRouter db
  assertTrue "/$batch metadata" (!batchRoute.metadata.batchable && !batchRoute.metadata.transactional && batchRoute.operationId == "batch")

@[test db postgres "Batch validation errors and per-operation forwarding."]
public def testValidationAndForwarding (db : AppFrame.Db .postgres) : IO Unit := do
  let (batchInitState, batchRoute) ← mkBatchedRouter db
  let callBatch (body : String) (headers : Array AppFrame.HTTP.Header := #[]) := do
    let some ep := batchRoute.toHttpEndpoint?
      | throw <| IO.userError "FAIL [batch]: missing HTTP endpoint"
    ep.handler batchInitState {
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

@[test db postgres "Batch commit and rollback propagate to the database."]
public def testCommitAndRollback (db : AppFrame.Db .postgres) : IO Unit := do
  ensureBatchTable db
  let (batchInitState, batchRoute) ← mkBatchedRouter db
  let callBatch (body : String) := do
    let some ep := batchRoute.toHttpEndpoint?
      | throw <| IO.userError "FAIL [batch]: missing HTTP endpoint"
    ep.handler batchInitState { method := "POST", path := "/$batch", body }

  let commitPayload := "[
    {\"id\":\"s1\",\"operationId\":\"batchStaticText\"},
    {\"id\":\"tx1\",\"kind\":\"transaction\",\"operations\":[
      {\"id\":\"i1\",\"operationId\":\"batchTxInsert\",\"body\":{\"id\":1,\"label\":\"one\"}},
      {\"id\":\"i2\",\"operationId\":\"customInsert\",\"body\":{\"id\":2,\"label\":\"two\"}},
      {\"id\":\"i3\",\"operationId\":\"batchInnerTx\",\"body\":{\"id\":3,\"label\":\"three\"}},
      {\"id\":\"i4\",\"operationId\":\"batchApiOnly\",\"body\":{\"id\":4,\"label\":\"four\"}}
    ]}
  ]"
  let commitRes ← callBatch commitPayload
  assertEq "batch commit status" commitRes.status 200
  match Lean.Json.parse commitRes.body with
  | .ok (.arr #[rS1, rTx1]) =>
    expectField "batch commit s1" rS1 "status" (Lean.toJson (200 : Int))
    expectField "batch commit tx1" rTx1 "committed" (Lean.Json.bool true)
  | _ => throw <| IO.userError s!"FAIL [batch commit parse]: {commitRes.body}"
  let committedRows ← db.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch commit rows" committedRows.size 4

  let _ ← db.execute "DELETE FROM batch_test"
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
  let rbRows ← db.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch rb rows" rbRows.size 1
  expectCol .postgres "batch rb row 0" rbRows[0]! "id" (14 : Int64)

@[test db postgres "Nested savepoint rollback preserves outer batch work."]
public def testNestedSavepointRollback (db : AppFrame.Db .postgres) : IO Unit := do
  ensureBatchTable db
  let (batchInitState, batchRoute) ← mkBatchedRouter db
  let callBatch (body : String) := do
    let some ep := batchRoute.toHttpEndpoint?
      | throw <| IO.userError "FAIL [batch]: missing HTTP endpoint"
    ep.handler batchInitState { method := "POST", path := "/$batch", body }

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
  let nestedRows ← db.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch nested default rows" nestedRows.size 2
  expectCol .postgres "batch nested row 0" nestedRows[0]! "id" (20 : Int64)
  expectCol .postgres "batch nested row 1" nestedRows[1]! "id" (22 : Int64)

  let _ ← db.execute "DELETE FROM batch_test"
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
  let nestedAbortRows ← db.query "SELECT id FROM batch_test ORDER BY id"
  assertEq "batch nested abort rows" nestedAbortRows.size 0

end AppFrameTests.Batching
