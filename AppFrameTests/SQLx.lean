module

import Lean.Data.Json
import AppFrame.Primitives
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.SQLx
import AppFrame.FFI.PgtestServer
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.SQLx

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure TestAppState where
  db : AppFrame.SQLx.Pool
  tx : AppFrame.SQLx.TxNestable
  label : String
  dupA : Nat
  dupB : Nat
  deriving AppFrame.State.FromState, AppFrame.State.WithTxState

private structure TestBatchState where
  db : AppFrame.SQLx.Pool
  tx : AppFrame.SQLx.TxNestable
  deriving AppFrame.State.FromState, AppFrame.State.WithTxState

private structure TestDbPayload where
  label : String
  method : String
  path : String
  schema : String
  deriving Lean.ToJson

@[http_route text get "/sqlx-test-static"]
private def testStaticText : String :=
  "static-ok"

@[http_route text get "/sqlx-test-db-text"]
private def testDbText (pool : AppFrame.SQLx.Pool) : IO String := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  return Lean.toJson rows |>.compress

@[http_route json post "/sqlx-test-db-json"]
private def testDbJson (req : AppFrame.HTTP.Request) (pool : AppFrame.SQLx.Pool) (label : String) : IO TestDbPayload := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  let schema ← match rows[0]? with
    | some r =>
      match (r.get "schema" : Except String String) with
      | .ok s => pure s
      | .error err => throw <| IO.userError s!"FAIL [testDbJson]: {err}"
    | none => throw <| IO.userError "FAIL [testDbJson]: missing row"
  pure { label, method := req.method, path := req.path, schema }

@[http_route text post "/sqlx-test-tx-insert"]
private def testTxInsert (req : AppFrame.HTTP.Request) (tx : AppFrame.SQLx.TxNestable) : IO String :=
  tx.withTx fun tx => do
    let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
      #[.int32 100, .text req.body]
    if req.body == "fail" then
      throw <| IO.userError "intentional handler failure"
    let rows ← tx.query "SELECT id, label FROM nest_test ORDER BY id"
    return Lean.toJson rows |>.compress

@[http_route text post "/sqlx-test-tx-no-tx"]
private def testTxNoTx (req : AppFrame.HTTP.Request) (tx : AppFrame.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
    #[.int32 200, .text req.body]
  if req.body == "fail" then
    throw <| IO.userError "intentional handler failure without withTx"
  let rows ← tx.query "SELECT id, label FROM nest_test ORDER BY id"
  return Lean.toJson rows |>.compress

private def ensureNestTable (pool : AppFrame.SQLx.Pool) : IO Unit := do
  let _ ← pool.execute "CREATE TABLE IF NOT EXISTS nest_test (id INT4 PRIMARY KEY, label TEXT NOT NULL)"
  let _ ← pool.execute "DELETE FROM nest_test"

private def testBasicQueryAndSchema (pool : AppFrame.SQLx.Pool) : IO Unit := do
  let basicRows ← pool.query "SELECT 1 AS one, 'hello' AS greeting, true AS flag, NULL::text AS empty"
  assertEq "basic row count" basicRows.size 1
  let row0 := basicRows[0]!
  expectCol "basic" row0 "one" (1 : Int32)
  expectCol "basic" row0 "greeting" ("hello" : String)
  expectCol "basic" row0 "flag" true
  expectCol "basic" row0 "empty" (none : Option String)

  let schemaRows ← pool.query "SELECT current_schema()::text AS schema"
  assertEq "schema row count" schemaRows.size 1
  match (schemaRows[0]!.get "schema" : Except String String) with
  | .error err => throw <| IO.userError s!"FAIL [schema]: missing/invalid 'schema': {err}"
  | .ok schema => assertTrue "schema starts with test_" (schema.startsWith "test_")

private def testTypedBindsAndExecute (pool : AppFrame.SQLx.Pool) : IO Unit := do
  let _ ← pool.execute
    "CREATE TABLE IF NOT EXISTS sqlx_runner_test (
      id INT4 PRIMARY KEY,
      small INT2 NOT NULL,
      big INT8 NOT NULL,
      flag BOOL NOT NULL,
      f32 FLOAT4 NOT NULL,
      ratio FLOAT8 NOT NULL,
      amount NUMERIC(10, 2) NOT NULL,
      name TEXT NOT NULL,
      note TEXT,
      raw_bytes BYTEA NOT NULL,
      uid UUID NOT NULL,
      created_at TIMESTAMPTZ NOT NULL,
      naive_ts TIMESTAMP NOT NULL,
      d DATE NOT NULL,
      t TIME NOT NULL,
      meta JSONB NOT NULL,
      tags TEXT[] NOT NULL,
      nums INT4[] NOT NULL,
      dur INTERVAL NOT NULL
    )"
  let _ ← pool.execute "DELETE FROM sqlx_runner_test"

  let sampleUuid : AppFrame.Primitives.Uuid := ⟨"01950000-0000-7000-8000-000000000001"⟩
  let sampleTs := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 1796040000
  let sampleCreatedAt : AppFrame.Primitives.CreatedAt := ⟨sampleTs⟩
  let sampleDate := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 30
  let sampleTime := Std.Time.PlainTime.ofHourMinuteSecondsNano 12 34 56 0
  let sampleNaiveTs : Std.Time.PlainDateTime := { date := sampleDate, time := sampleTime }
  let sampleBytes := ByteArray.mk #[0xde, 0xad, 0xbe, 0xef]
  let sampleDecimal : AppFrame.Primitives.Decimal 10 2 := ⟨"12.34"⟩
  let sampleJson := Lean.Json.mkObj [("k", Lean.Json.str "v")]
  let sampleVersion : AppFrame.Primitives.Version := ⟨9000000000⟩
  let sampleDeletedAt : AppFrame.Primitives.DeletedAt := {}
  let insertedRows ← pool.query
    "INSERT INTO sqlx_runner_test (id, small, big, flag, f32, ratio, amount, name, note, raw_bytes, uid, created_at, naive_ts, d, t, meta, tags, nums, dur)
     VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14, $15, $16, $17, $18, INTERVAL '2 days 03:00:00')
     RETURNING id, small, big, flag, f32, ratio, amount, name, note, raw_bytes, uid, created_at, naive_ts, d, t, meta, tags, nums, dur"
    #[
      (42 : Int32),
      (7 : Int16),
      sampleVersion,
      true,
      (2.5 : Float32),
      (1.5 : Float),
      sampleDecimal,
      "widget",
      sampleDeletedAt,
      sampleBytes,
      sampleUuid,
      sampleCreatedAt,
      sampleNaiveTs,
      sampleDate,
      sampleTime,
      sampleJson,
      (#["a", "b"] : Array String),
      (#[10, 20] : Array Int32)
    ]
  assertEq "insert row count" insertedRows.size 1
  let ins := insertedRows[0]!
  expectCol "insert" ins "id" (42 : Int32)
  expectCol "insert" ins "small" (7 : Int16)
  expectCol "insert" ins "big" sampleVersion
  expectCol "insert" ins "flag" true
  expectCol "insert" ins "f32" (2.5 : Float32)
  expectCol "insert" ins "ratio" (1.5 : Float)
  expectCol "insert" ins "amount" sampleDecimal
  expectCol "insert" ins "name" ("widget" : String)
  expectCol "insert" ins "note" sampleDeletedAt
  expectCol "insert" ins "raw_bytes" sampleBytes
  expectCol "insert" ins "uid" sampleUuid
  expectCol "insert" ins "created_at" sampleCreatedAt
  expectCol "insert" ins "naive_ts" sampleNaiveTs
  expectCol "insert" ins "d" sampleDate
  expectCol "insert" ins "t" sampleTime
  expectCol "insert" ins "meta" sampleJson
  expectCol "insert" ins "tags" (#["a", "b"] : Array String)
  expectCol "insert" ins "nums" (#[10, 20] : Array Int)
  expectCol "insert" ins "dur" (AppFrame.Postgres.SqlValue.interval 0 2 10800000000)

  let updated ← pool.execute
    "UPDATE sqlx_runner_test SET name = $1, tags = $2 WHERE id = $3"
    #[.text "gadget", (#[] : Array String), .int32 42]
  assertEq "execute rowsAffected" updated 1
  let emptyTagRows ← pool.query "SELECT tags FROM sqlx_runner_test WHERE id = $1" #[(42 : Int32)]
  assertEq "empty tags row count" emptyTagRows.size 1
  expectCol "empty tags" emptyTagRows[0]! "tags" (#[] : Array String)

private def testTransactions (pool : AppFrame.SQLx.Pool) : IO Unit := do
  let _ ← pool.execute "CREATE TABLE IF NOT EXISTS tx_test (id INT4 PRIMARY KEY, label TEXT NOT NULL)"
  let _ ← pool.execute "DELETE FROM tx_test"
  pool.withTx fun tx => do
    let n ← tx.execute "INSERT INTO tx_test (id, label) VALUES ($1, $2)" #[.int32 1, .text "committed"]
    assertEq "tx commit rows" n 1

  assertThrows (α := Unit) "tx rollback" do
    pool.withTx fun tx => do
      let _ ← tx.execute "INSERT INTO tx_test (id, label) VALUES ($1, $2)" #[.int32 2, .text "aborted"]
      throw <| IO.userError "intentional rollback"

  let txRows ← pool.query "SELECT id, label FROM tx_test ORDER BY id"
  assertEq "tx select count" txRows.size 1
  expectCol "tx select" txRows[0]! "id" (1 : Int32)
  expectCol "tx select" txRows[0]! "label" ("committed" : String)

private def testHttpStateDiWithPool (pool : AppFrame.SQLx.Pool) : IO Unit := do
  let appState : TestAppState := {
    db := pool
    tx := AppFrame.SQLx.TxNestable.fromPool pool
    label := "runner-di"
    dupA := 1
    dupB := 2
  }
  let router := AppFrame.HTTP.Router.empty
    |>.addRoute testStaticText.route
    |>.addRoute testDbText.route
    |>.addRoute testDbJson.route
  let server := AppFrame.HTTP.Server.withState appState
    |>.addEndpoints router.toEndpoints
  let (r0, r1, r2) ← match server.endpoints.toList with
    | [a, b, c] => pure (a, b, c)
    | _ => throw <| IO.userError s!"FAIL [http di]: expected 3 endpoints, got {server.endpoints.size}"

  let res0 ← r0.handler server.state { method := "GET", path := "/sqlx-test-static" }
  assertEq "http di static status" res0.status 200
  assertEq "http di static body" res0.body "static-ok"

  let res1 ← r1.handler server.state { method := "GET", path := "/sqlx-test-db-text" }
  assertEq "http di db text status" res1.status 200
  let dbTextRows ← parseRows "http di db text" res1.body
  assertEq "http di db text count" dbTextRows.size 1

  let res2 ← r2.handler server.state { method := "POST", path := "/sqlx-test-db-json" }
  assertEq "http di db json status" res2.status 200
  match Lean.Json.parse res2.body with
  | .error err => throw <| IO.userError s!"FAIL [http di db json]: invalid JSON '{res2.body}': {err}"
  | .ok j =>
    expectField "http di db json" j "label" (Lean.Json.str "runner-di")
    expectField "http di db json" j "method" (Lean.Json.str "POST")
    expectField "http di db json" j "path" (Lean.Json.str "/sqlx-test-db-json")
    match j.getObjValAs? String "schema" with
    | .error err => throw <| IO.userError s!"FAIL [http di db json]: missing schema: {err}"
    | .ok s => assertTrue "http di db json schema" (s.startsWith "test_")

  let directRows ← AppFrame.State.WithState.withState appState fun (tx : AppFrame.SQLx.TxNestable) => do
    tx.query "SELECT current_schema()::text AS schema"
  assertEq "WithState TxNestable direct" directRows.size 1

private def testTxNestableDirectAndHttp (pool : AppFrame.SQLx.Pool) : IO Unit := do
  ensureNestTable pool
  pool.withTx fun outer => do
    let _ ← outer.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 1, .text "outer"]
    outer.withTx fun sp1 => do
      let _ ← sp1.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 2, .text "sp1"]
      assertThrows (α := Unit) "TxNestable sp2" do
        sp1.withTx fun sp2 => do
          let _ ← sp2.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 3, .text "sp2-abort"]
          throw <| IO.userError "abort sp2"
    assertThrows (α := Unit) "TxNestable sp1b" do
      outer.withTx fun sp1b => do
        let _ ← sp1b.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 4, .text "sp1b-abort"]
        throw <| IO.userError "abort sp1b"

  let nestRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "TxNestable direct count" nestRows.size 2
  expectCol "TxNestable direct 0" nestRows[0]! "id" (1 : Int32)
  expectCol "TxNestable direct 1" nestRows[1]! "id" (2 : Int32)

  let appState : TestAppState := {
    db := pool
    tx := AppFrame.SQLx.TxNestable.fromPool pool
    label := "runner-di"
    dupA := 1
    dupB := 2
  }
  let txRoute : AppFrame.HTTP.Endpoint TestAppState := testTxInsert.route |>.toEndpoint
  let _ ← pool.execute "DELETE FROM nest_test"
  let okRes ← txRoute.handler appState { method := "POST", path := "/sqlx-test-tx-insert", body := "top-ok" }
  assertEq "http tx top-ok" okRes.status 200
  assertThrows "http tx top-fail" do
    txRoute.handler appState { method := "POST", path := "/sqlx-test-tx-insert", body := "fail" }
  let topRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "http tx top count" topRows.size 1
  expectCol "http tx top" topRows[0]! "label" ("top-ok" : String)

  let noTxRoute : AppFrame.HTTP.Endpoint TestAppState := testTxNoTx.route |>.toEndpoint
  let _ ← pool.execute "DELETE FROM nest_test"
  assertThrows "http tx no-tx-fail" do
    noTxRoute.handler appState { method := "POST", path := "/sqlx-test-tx-no-tx", body := "fail" }
  let noTxRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "http tx no-tx count" noTxRows.size 1
  expectCol "http tx no-tx" noTxRows[0]! "id" (200 : Int32)

  let _ ← pool.execute "DELETE FROM nest_test"
  let batchRoute : AppFrame.HTTP.Endpoint TestBatchState := testTxInsert.route |>.toEndpoint
  pool.withTx fun outerTx => do
    let _ ← outerTx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 10, .text "batch-outer"]
    let batchState : TestBatchState := { db := pool, tx := outerTx }
    assertThrows "http tx batch fail" do
      batchRoute.handler batchState { method := "POST", path := "/sqlx-test-tx-insert", body := "fail" }
    let batchOkRes ← batchRoute.handler batchState { method := "POST", path := "/sqlx-test-tx-insert", body := "batch-ok" }
    let batchRows ← parseRows "http tx batch ok" batchOkRes.body
    assertEq "http tx batch ok count" batchRows.size 2
    expectField "http tx batch ok 0" batchRows[0]! "id" (Lean.toJson (10 : Int))
    expectField "http tx batch ok 1" batchRows[1]! "id" (Lean.toJson (100 : Int))

  let committedBatchRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "http tx batch committed count" committedBatchRows.size 2

  let _ ← pool.execute "DELETE FROM nest_test"
  assertThrows (α := Unit) "http tx batch outer rollback" do
    pool.withTx fun outerTx => do
      let batchState : TestBatchState := { db := pool, tx := outerTx }
      let _ ← batchRoute.handler batchState { method := "POST", path := "/sqlx-test-tx-insert", body := "will-rollback" }
      throw <| IO.userError "abort outer batch"
  let afterOuterAbort ← pool.query "SELECT id FROM nest_test"
  assertEq "http tx batch after outer abort" afterOuterAbort.size 0

private def testIsolatedPools : IO Unit := do
  let urlA ← AppFrame.FFI.PgtestServer.start
  let urlB ← AppFrame.FFI.PgtestServer.start
  AppFrame.SQLx.withPool urlA fun poolA =>
    AppFrame.SQLx.withPool urlB fun poolB => do
      let _ ← poolA.execute "CREATE TABLE only_in_a (id INT4)"
      let regRows ← poolB.query "SELECT to_regclass('only_in_a')::text AS tbl"
      assertEq "isolated pools count" regRows.size 1
      expectCol "isolated pools" regRows[0]! "tbl" (none : Option String)

public def dbSuite (pool : AppFrame.SQLx.Pool) : TestSuite := {
  name := "AppFrame.SQLx"
  isDb := true
  cases := [
    { name := "basicQueryAndSchema", run := testBasicQueryAndSchema pool },
    { name := "typedBindsAndExecute", run := testTypedBindsAndExecute pool },
    { name := "transactions", run := testTransactions pool },
    { name := "httpStateDiWithPool", run := testHttpStateDiWithPool pool },
    { name := "txNestableDirectAndHttp", run := testTxNestableDirectAndHttp pool },
    { name := "isolatedPools", run := testIsolatedPools }
  ]
}

end AppFrameTests.SQLx
