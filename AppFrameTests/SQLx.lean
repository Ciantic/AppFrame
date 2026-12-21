module

import Lean.Data.Json
import AppFrame.Primitives
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
public import AppFrame.Postgres
import AppFrame.SQLx
import AppFrame.FFI.PgtestServer
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.SQLx

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private structure TestAppState where
  db : AppFrame.Db .postgres
  label : String
  dupA : Nat
  dupB : Nat
  deriving AppFrame.State.FromState

private structure TestBatchState where
  db : AppFrame.Db .postgres
  deriving AppFrame.State.FromState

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
private def testDbText (db : AppFrame.Db .postgres) : IO String := do
  let rows ← db.query "SELECT current_schema()::text AS schema"
  return Lean.toJson rows |>.compress

@[http_route json post "/sqlx-test-db-json"]
private def testDbJson (req : AppFrame.HTTP.Request) (db : AppFrame.Db .postgres) (label : String) : IO TestDbPayload := do
  let rows ← db.query "SELECT current_schema()::text AS schema"
  let schema ← match rows[0]? with
    | some r =>
      match (AppFrame.Sql.SqlRow.get .postgres r "schema" : Except String String) with
      | .ok s => pure s
      | .error err => throw <| IO.userError s!"FAIL [testDbJson]: {err}"
    | none => throw <| IO.userError "FAIL [testDbJson]: missing row"
  pure { label, method := req.method, path := req.path, schema }

@[http_route text post "/sqlx-test-tx-insert"]
private def testTxInsert (req : AppFrame.HTTP.Request) (db : AppFrame.Db .postgres) : IO String :=
  db.withTx fun tx => do
    let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
      #[.int32 100, .text req.body]
    if req.body == "fail" then
      throw <| IO.userError "intentional handler failure"
    let rows ← tx.query "SELECT id, label FROM nest_test ORDER BY id"
    return Lean.toJson rows |>.compress

@[http_route text post "/sqlx-test-tx-no-tx"]
private def testTxNoTx (req : AppFrame.HTTP.Request) (db : AppFrame.Db .postgres) : IO String := do
  let _ ← db.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
    #[.int32 200, .text req.body]
  if req.body == "fail" then
    throw <| IO.userError "intentional handler failure without withTx"
  let rows ← db.query "SELECT id, label FROM nest_test ORDER BY id"
  return Lean.toJson rows |>.compress

private def ensureNestTable (db : AppFrame.Db .postgres) : IO Unit := do
  let _ ← db.execute "DROP TABLE IF EXISTS nest_test"
  let _ ← db.execute "CREATE TABLE nest_test (id BIGINT PRIMARY KEY, label TEXT NOT NULL)"

@[test db postgres "Basic query and schema."]
public def testBasicQueryAndSchema (db : AppFrame.Db .postgres) : IO Unit := do
  let basicRows ← db.query "SELECT 1 AS one, 'hello' AS greeting, true AS flag, NULL::text AS empty"
  assertEq "basic row count" basicRows.size 1
  let row0 := basicRows[0]!
  expectCol .postgres "basic" row0 "one" (1 : Int32)
  expectCol .postgres "basic" row0 "greeting" ("hello" : String)
  expectCol .postgres "basic" row0 "flag" true
  expectCol .postgres "basic" row0 "empty" (none : Option String)

  let schemaRows ← db.query "SELECT current_schema()::text AS schema"
  assertEq "schema row count" schemaRows.size 1
  match (AppFrame.Sql.SqlRow.get .postgres schemaRows[0]! "schema" : Except String String) with
  | .error err => throw <| IO.userError s!"FAIL [schema]: missing/invalid 'schema': {err}"
  | .ok schema => assertTrue "schema starts with test_" (schema.startsWith "test_")

@[test db postgres "Typed binds and execute."]
public def testTypedBindsAndExecute (db : AppFrame.Db .postgres) : IO Unit := do
  let _ ← db.execute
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
      nums INT4[] NOT NULL
    )"
  let _ ← db.execute "DELETE FROM sqlx_runner_test"

  let sampleUuid : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000001"⟩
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
  let encVersion ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleVersion
  let encDecimal ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleDecimal
  let encDeletedAt ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleDeletedAt
  let encBytes ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleBytes
  let encUuid ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleUuid
  let encCreatedAt ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleCreatedAt
  let encNaiveTs ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleNaiveTs
  let encDate ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleDate
  let encTime ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleTime
  let encJson ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) sampleJson
  let encTags ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) (#["a", "b"] : Array String)
  let encNums ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) (#[10, 20] : Array Int32)
  let insertedRows ← db.query
    "INSERT INTO sqlx_runner_test (id, small, big, flag, f32, ratio, amount, name, note, raw_bytes, uid, created_at, naive_ts, d, t, meta, tags, nums)
     VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14, $15, $16, $17, $18)
     RETURNING id, small, big, flag, f32, ratio, amount, name, note, raw_bytes, uid, created_at, naive_ts, d, t, meta, tags, nums"
    #[
      .int32 42,
      .int16 7,
      encVersion,
      .bool true,
      .float32 2.5,
      .float64 1.5,
      encDecimal,
      .text "widget",
      encDeletedAt,
      encBytes,
      encUuid,
      encCreatedAt,
      encNaiveTs,
      encDate,
      encTime,
      encJson,
      encTags,
      encNums
    ]
  assertEq "insert row count" insertedRows.size 1
  let ins := insertedRows[0]!
  expectCol .postgres "insert" ins "id" (42 : Int32)
  expectCol .postgres "insert" ins "small" (7 : Int16)
  expectCol .postgres "insert" ins "big" sampleVersion
  expectCol .postgres "insert" ins "flag" true
  expectCol .postgres "insert" ins "f32" (2.5 : Float32)
  expectCol .postgres "insert" ins "ratio" (1.5 : Float)
  expectCol .postgres "insert" ins "amount" sampleDecimal
  expectCol .postgres "insert" ins "name" ("widget" : String)
  expectCol .postgres "insert" ins "note" sampleDeletedAt
  expectCol .postgres "insert" ins "raw_bytes" sampleBytes
  expectCol .postgres "insert" ins "uid" sampleUuid
  expectCol .postgres "insert" ins "created_at" sampleCreatedAt
  expectCol .postgres "insert" ins "naive_ts" sampleNaiveTs
  expectCol .postgres "insert" ins "d" sampleDate
  expectCol .postgres "insert" ins "t" sampleTime
  expectCol .postgres "insert" ins "meta" sampleJson
  expectCol .postgres "insert" ins "tags" (#["a", "b"] : Array String)
  expectCol .postgres "insert" ins "nums" (#[10, 20] : Array Int)

  let emptyTags ← IO.ofExcept <| AppFrame.Sql.SqlColumn.encode (b := .postgres) (#[] : Array String)
  let updated ← db.execute
    "UPDATE sqlx_runner_test SET name = $1, tags = $2 WHERE id = $3"
    #[.text "gadget", emptyTags, .int32 42]
  assertEq "execute rowsAffected" updated 1
  let emptyTagRows ← db.query "SELECT tags FROM sqlx_runner_test WHERE id = $1" #[.int32 42]
  assertEq "empty tags row count" emptyTagRows.size 1
  expectCol .postgres "empty tags" emptyTagRows[0]! "tags" (#[] : Array String)

@[test db postgres "Transaction commit, rollback, and nesting."]
public def testTransactions (db : AppFrame.Db .postgres) : IO Unit := do
  let _ ← db.execute "DROP TABLE IF EXISTS tx_test"
  let _ ← db.execute "CREATE TABLE tx_test (id BIGINT PRIMARY KEY, label TEXT NOT NULL)"
  db.withTx fun tx => do
    let n ← tx.execute "INSERT INTO tx_test (id, label) VALUES ($1, $2)" #[.int64 1, .text "committed"]
    assertEq "tx commit rows" n 1

  assertThrows (α := Unit) "tx rollback" do
    db.withTx fun tx => do
      let _ ← tx.execute "INSERT INTO tx_test (id, label) VALUES ($1, $2)" #[.int64 2, .text "aborted"]
      throw <| IO.userError "intentional rollback"

  let txRows ← db.query "SELECT id, label FROM tx_test ORDER BY id"
  assertEq "tx select count" txRows.size 1
  expectCol .postgres "tx select" txRows[0]! "id" (1 : Int64)
  expectCol .postgres "tx select" txRows[0]! "label" ("committed" : String)

@[test db postgres "HTTP state built from a database handle and nested transaction."]
public def testHttpStateDi (db : AppFrame.Db .postgres) : IO Unit := do
  let appState : TestAppState := {
    db
    label := "runner-di"
    dupA := 1
    dupB := 2
  }
  let router := AppFrame.Api.Router.empty
    |>.addRoute testStaticText.route
    |>.addRoute testDbText.route
    |>.addRoute testDbJson.route
  let server := AppFrame.HTTP.Server.withState appState
    |>.addEndpoints router.toHttpEndpoints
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

  let directDb : AppFrame.Db .postgres := AppFrame.State.FromState.fromState appState
  let directRows ← directDb.query "SELECT current_schema()::text AS schema"
  assertEq "FromState Db direct" directRows.size 1

@[test db postgres "Nested Db transactions direct and HTTP."]
public def testNestedTxDirectAndHttp (db : AppFrame.Db .postgres) : IO Unit := do
  ensureNestTable db
  db.withTx fun outer => do
    let _ ← outer.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 1, .text "outer"]
    outer.withTx fun sp1 => do
      let _ ← sp1.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 2, .text "sp1"]
      assertThrows (α := Unit) "Db sp2" do
        sp1.withTx fun sp2 => do
          let _ ← sp2.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 3, .text "sp2-abort"]
          throw <| IO.userError "abort sp2"
    assertThrows (α := Unit) "Db sp1b" do
      outer.withTx fun sp1b => do
        let _ ← sp1b.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 4, .text "sp1b-abort"]
        throw <| IO.userError "abort sp1b"

  let nestRows ← db.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "Db nested direct count" nestRows.size 2
  expectCol .postgres "Db nested direct 0" nestRows[0]! "id" (1 : Int64)
  expectCol .postgres "Db nested direct 1" nestRows[1]! "id" (2 : Int64)

  let appState : TestAppState := {
    db
    label := "runner-di"
    dupA := 1
    dupB := 2
  }
  let txRoute : AppFrame.HTTP.Endpoint TestAppState := (testTxInsert.route (S := TestAppState)).toHttpEndpoint?.get!
  let _ ← db.execute "DELETE FROM nest_test"
  let okRes ← txRoute.handler appState { method := "POST", path := "/sqlx-test-tx-insert", body := "top-ok" }
  assertEq "http tx top-ok" okRes.status 200
  assertThrows "http tx top-fail" do
    txRoute.handler appState { method := "POST", path := "/sqlx-test-tx-insert", body := "fail" }
  let topRows ← db.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "http tx top count" topRows.size 1
  expectCol .postgres "http tx top" topRows[0]! "label" ("top-ok" : String)

  let noTxRoute : AppFrame.HTTP.Endpoint TestAppState := (testTxNoTx.route (S := TestAppState)).toHttpEndpoint?.get!
  let _ ← db.execute "DELETE FROM nest_test"
  assertThrows "http tx no-tx-fail" do
    noTxRoute.handler appState { method := "POST", path := "/sqlx-test-tx-no-tx", body := "fail" }
  let noTxRows ← db.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "http tx no-tx count" noTxRows.size 1
  expectCol .postgres "http tx no-tx" noTxRows[0]! "id" (200 : Int64)

  let _ ← db.execute "DELETE FROM nest_test"
  let batchRoute : AppFrame.HTTP.Endpoint TestBatchState := (testTxInsert.route (S := TestBatchState)).toHttpEndpoint?.get!
  db.withTx fun outerTx => do
    let _ ← outerTx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 10, .text "batch-outer"]
    let batchState : TestBatchState := { db := outerTx }
    assertThrows "http tx batch fail" do
      batchRoute.handler batchState { method := "POST", path := "/sqlx-test-tx-insert", body := "fail" }
    let batchOkRes ← batchRoute.handler batchState { method := "POST", path := "/sqlx-test-tx-insert", body := "batch-ok" }
    let batchRows ← parseRows "http tx batch ok" batchOkRes.body
    assertEq "http tx batch ok count" batchRows.size 2
    expectField "http tx batch ok 0" batchRows[0]! "id" (Lean.toJson (10 : Int))
    expectField "http tx batch ok 1" batchRows[1]! "id" (Lean.toJson (100 : Int))

  let committedBatchRows ← db.query "SELECT id, label FROM nest_test ORDER BY id"
  assertEq "http tx batch committed count" committedBatchRows.size 2

  let _ ← db.execute "DELETE FROM nest_test"
  assertThrows (α := Unit) "http tx batch outer rollback" do
    db.withTx fun outerTx => do
      let batchState : TestBatchState := { db := outerTx }
      let _ ← batchRoute.handler batchState { method := "POST", path := "/sqlx-test-tx-insert", body := "will-rollback" }
      throw <| IO.userError "abort outer batch"
  let afterOuterAbort ← db.query "SELECT id FROM nest_test"
  assertEq "http tx batch after outer abort" afterOuterAbort.size 0

-- Uses `@[test db postgres]` so `--unit` and SQLite-only runs skip PgtestServer startup.
@[test db postgres "Isolated pools keep separate transactions and connections."]
public def testIsolatedPools (_db : AppFrame.Db .postgres) : IO Unit := do
  let urlA ← AppFrame.FFI.PgtestServer.start
  let urlB ← AppFrame.FFI.PgtestServer.start
  AppFrame.SQLx.withPool urlA (target := .postgres) fun poolA =>
    AppFrame.SQLx.withPool urlB (target := .postgres) fun poolB => do
      let _ ← poolA.execute "CREATE TABLE only_in_a (id INT4)"
      let regRows ← poolB.query "SELECT to_regclass('only_in_a')::text AS tbl"
      assertEq "isolated pools count" regRows.size 1
      expectCol .postgres "isolated pools" regRows[0]! "tbl" (none : Option String)

end AppFrameTests.SQLx
