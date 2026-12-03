module

import Lean.Data.Json
import AppFrame.Primitives
import AppFrame.Validation
import AppFrame.Validation.Deriving
import AppFrame.Runner.State
import AppFrame.Runner.HTTPServer
import AppFrame.Runner.SQLx
import AppFrame.Runner.Batching
import AppFrame.Runner.PgtestServer

private structure TestAppState where
  db : AppFrame.Runner.SQLx.Pool
  tx : AppFrame.Runner.SQLx.TxNestable
  label : String
  dupA : Nat
  dupB : Nat
  deriving AppFrame.Runner.State.FromState, AppFrame.Runner.State.WithTxState

private structure TestBatchState where
  db : AppFrame.Runner.SQLx.Pool
  tx : AppFrame.Runner.SQLx.TxNestable
  deriving AppFrame.Runner.State.FromState, AppFrame.Runner.State.WithTxState

private structure TestDbPayload where
  label : String
  method : String
  path : String
  schema : String
  deriving Lean.ToJson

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
  schema : String
  deriving Lean.ToJson

@[http_route text get "/test-static"]
private def testStaticText : String :=
  "static-ok"

@[http_route text get "/test-db-text"]
private def testDbText (pool : AppFrame.Runner.SQLx.Pool) : IO String := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  return Lean.toJson rows |>.compress

@[http_route json post "/test-db-json"]
private def testDbJson (req : AppFrame.Runner.HTTPServer.Request) (pool : AppFrame.Runner.SQLx.Pool) (label : String) : IO TestDbPayload := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  let schema ← match rows[0]? with
    | some r =>
      match (r.get "schema" : Except String String) with
      | .ok s => pure s
      | .error err => throw <| IO.userError s!"FAIL [testDbJson]: {err}"
    | none => throw <| IO.userError "FAIL [testDbJson]: missing row"
  pure { label, method := req.method, path := req.path, schema }

@[http_route text post "/test-tx-insert"]
private def testTxInsert (req : AppFrame.Runner.HTTPServer.Request) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String :=
  tx.withTx fun tx => do
    let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
      #[.int32 100, .text req.body]
    if req.body == "fail" then
      throw <| IO.userError "intentional handler failure"
    let rows ← tx.query "SELECT id, label FROM nest_test ORDER BY id"
    return Lean.toJson rows |>.compress

@[http_route text post "/test-tx-no-tx"]
private def testTxNoTx (req : AppFrame.Runner.HTTPServer.Request) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
    #[.int32 200, .text req.body]
  if req.body == "fail" then
    throw <| IO.userError "intentional handler failure without withTx"
  let rows ← tx.query "SELECT id, label FROM nest_test ORDER BY id"
  return Lean.toJson rows |>.compress

@[http_route post "/test-json-input"]
private def testJsonInput (input : TestCreateInput) (pool : AppFrame.Runner.SQLx.Pool) : IO TestCreateOutput := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  let schema ← match rows[0]? with
    | some r =>
      match (r.get "schema" : Except String String) with
      | .ok s => pure s
      | .error err => throw <| IO.userError s!"FAIL [testJsonInput]: {err}"
    | none => throw <| IO.userError "FAIL [testJsonInput]: missing row"
  pure { id := input.id, content := input.content, schema }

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
  schema : String
  deriving Lean.ToJson

@[http_route get "/test-query-input", http_query_param query]
private def testQueryInput (query : TestQueryInput) : String :=
  s!"query:{query.q}:{query.tag.getD ""}"

@[http_query_param query, http_route get "/test-query-reversed"]
private def testQueryReversed (query : TestQueryInput) : String :=
  s!"query-rev:{query.q}"

@[http_route post "/test-query-and-body", http_query_param query, http_body_param body]
private def testQueryAndBody (query : TestQueryInput) (body : TestCreateInput)
    (pool : AppFrame.Runner.SQLx.Pool) : IO TestQueryAndBodyOutput := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  let schema ← match rows[0]? with
    | some r =>
      match (r.get "schema" : Except String String) with
      | .ok s => pure s
      | .error err => throw <| IO.userError s!"FAIL [testQueryAndBody]: {err}"
    | none => throw <| IO.userError "FAIL [testQueryAndBody]: missing row"
  pure { q := query.q, id := body.id, schema }

@[http_route text post "/test-text-body", http_body_param input]
private def testTextBody (input : TestCreateInput) : String :=
  s!"text-body:{input.id}:{input.content}"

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

@[http_route post "/batch/insert"]
private def batchTxInsert (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  return s!"inserted:{input.id}"

@[http_route post "/batch/insert-custom", http_operation_id "customInsert"]
private def batchTxInsertCustom (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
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
    let _ ← inner.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
      #[.int32 (Int32.ofInt input.id), .text input.label]
    return s!"inner:{input.id}"

@[http_route post "/batch/throw"]
private def batchThrow (input : BatchItemInput) (tx : AppFrame.Runner.SQLx.TxNestable) : IO String := do
  let _ ← tx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)"
    #[.int32 (Int32.ofInt input.id), .text input.label]
  throw <| IO.userError "boom-in-tx"

private def parseRows (label : String) (jsonStr : String) : IO (Array Lean.Json) := do
  match Lean.Json.parse jsonStr with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: invalid JSON '{jsonStr}': {err}"
  | .ok j =>
    match j with
    | .arr rows => return rows
    | _ => throw <| IO.userError s!"FAIL [{label}]: expected JSON array, got {j.compress}"

private def expectField (label : String) (row : Lean.Json) (key : String) (expected : Lean.Json) : IO Unit := do
  match row.getObjVal? key with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: missing field '{key}': {err}"
  | .ok actual =>
    if actual != expected then
      throw <| IO.userError s!"FAIL [{label}]: field '{key}' expected {expected.compress}, got {actual.compress}"

private def expectCol [AppFrame.Postgres.FromSqlValue α] [BEq α]
    (label : String) (row : AppFrame.Postgres.SqlRow) (col : String) (expected : α) : IO Unit := do
  match (row.get col : Except String α) with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: column '{col}' decode error: {err}"
  | .ok actual =>
    if actual != expected then
      throw <| IO.userError s!"FAIL [{label}]: column '{col}' value mismatch (got {repr (row.getRaw? col)})"

public def main : IO Unit := do
  let url ← AppFrame.Runner.PgtestServer.start
  AppFrame.Runner.SQLx.withPool url (config := { maxConnections := 4, minConnections := 1 }) fun pool => do
    -- Basic query without parameters
    let basicRows ← pool.query "SELECT 1 AS one, 'hello' AS greeting, true AS flag, NULL::text AS empty"
    if basicRows.size != 1 then
      throw <| IO.userError s!"FAIL [basic]: expected 1 row, got {basicRows.size}"
    let row0 := basicRows[0]!
    expectCol "basic" row0 "one" (1 : Int32)
    expectCol "basic" row0 "greeting" ("hello" : String)
    expectCol "basic" row0 "flag" true
    expectCol "basic" row0 "empty" (none : Option String)

    -- Verify isolated schema from search_path
    let schemaRows ← pool.query "SELECT current_schema()::text AS schema"
    if schemaRows.size != 1 then
      throw <| IO.userError s!"FAIL [schema]: expected 1 row, got {schemaRows.size}"
    match (schemaRows[0]!.get "schema" : Except String String) with
    | .error err =>
      throw <| IO.userError s!"FAIL [schema]: missing/invalid 'schema': {err}"
    | .ok schema =>
      if !schema.startsWith "test_" then
        throw <| IO.userError s!"FAIL [schema]: expected schema starting with 'test_', got '{schema}'"

    -- Typed SqlParam binds without SQL casts & extended column decoding via ToSqlParam / FromSqlValue
    let _ ← pool.execute
      "CREATE TABLE sqlx_runner_test (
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

    let sampleUuid : AppFrame.Primitives.Uuid := { value := "01950000-0000-7000-8000-000000000001" }
    let sampleTs := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 1796040000
    let sampleCreatedAt : AppFrame.Primitives.CreatedAt := { value := sampleTs }
    let sampleDate := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 30
    let sampleTime := Std.Time.PlainTime.ofHourMinuteSecondsNano 12 34 56 0
    let sampleNaiveTs : Std.Time.PlainDateTime := { date := sampleDate, time := sampleTime }
    let sampleBytes := ByteArray.mk #[0xde, 0xad, 0xbe, 0xef]
    let sampleDecimal : AppFrame.Postgres.PgTypes.Decimal := { value := "12.34" }
    let sampleJson := Lean.Json.mkObj [("k", Lean.Json.str "v")]
    let sampleVersion : AppFrame.Primitives.Version := { value := 9000000000 }
    let sampleDeletedAt : AppFrame.Primitives.DeletedAt := {}
    let insertedRows ← pool.query
      "INSERT INTO sqlx_runner_test (id, small, big, flag, f32, ratio, amount, name, note, raw_bytes, uid, created_at, naive_ts, d, t, meta, tags, nums, dur)
       VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14, $15, $16, ARRAY['a', 'b'], ARRAY[10, 20], INTERVAL '2 days 03:00:00')
       RETURNING id, small, big, flag, f32, ratio, amount, name, note, raw_bytes, uid, created_at, naive_ts, d, t, meta, tags, nums, dur"
      #[
        AppFrame.Postgres.toSqlParam (42 : Int32),
        AppFrame.Postgres.toSqlParam (7 : Int16),
        AppFrame.Postgres.toSqlParam sampleVersion,
        AppFrame.Postgres.toSqlParam true,
        AppFrame.Postgres.toSqlParam (2.5 : Float32),
        AppFrame.Postgres.toSqlParam (1.5 : Float),
        AppFrame.Postgres.toSqlParam sampleDecimal,
        AppFrame.Postgres.toSqlParam ("widget" : String),
        AppFrame.Postgres.toSqlParam sampleDeletedAt,
        AppFrame.Postgres.toSqlParam sampleBytes,
        AppFrame.Postgres.toSqlParam sampleUuid,
        AppFrame.Postgres.toSqlParam sampleCreatedAt,
        AppFrame.Postgres.toSqlParam sampleNaiveTs,
        AppFrame.Postgres.toSqlParam sampleDate,
        AppFrame.Postgres.toSqlParam sampleTime,
        AppFrame.Postgres.toSqlParam sampleJson
      ]
    if insertedRows.size != 1 then
      throw <| IO.userError s!"FAIL [insert]: expected 1 row, got {insertedRows.size}"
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

    -- Pool.execute rowsAffected
    let updated ← pool.execute
      "UPDATE sqlx_runner_test SET name = $1 WHERE id = $2"
      #[.text "gadget", .int32 42]
    if updated != 1 then
      throw <| IO.userError s!"FAIL [execute]: expected 1 row affected, got {updated}"

    -- Transaction commit
    let _ ← pool.execute "CREATE TABLE tx_test (id INT4 PRIMARY KEY, label TEXT NOT NULL)"
    pool.withTx fun tx => do
      let n ← tx.execute "INSERT INTO tx_test (id, label) VALUES ($1, $2)" #[.int32 1, .text "committed"]
      if n != 1 then
        throw <| IO.userError s!"FAIL [tx commit]: expected 1 row inserted, got {n}"

    -- Transaction rollback on exception
    let mut rolledBack := false
    try
      pool.withTx fun tx => do
        let _ ← tx.execute "INSERT INTO tx_test (id, label) VALUES ($1, $2)" #[.int32 2, .text "aborted"]
        throw <| IO.userError "intentional rollback"
    catch _ =>
      rolledBack := true
    if !rolledBack then
      throw <| IO.userError "FAIL [tx rollback]: expected exception"

    let txRows ← pool.query "SELECT id, label FROM tx_test ORDER BY id"
    if txRows.size != 1 then
      throw <| IO.userError s!"FAIL [tx select]: expected 1 committed row, got {txRows.size}"
    expectCol "tx select" txRows[0]! "id" (1 : Int32)
    expectCol "tx select" txRows[0]! "label" ("committed" : String)

    -- HTTPServer FromState + FromRequest dependency injection with AppFrame.Runner.SQLx.Pool
    let appState : TestAppState := {
      db := pool
      tx := AppFrame.Runner.SQLx.TxNestable.fromPool pool
      label := "runner-di"
      dupA := 1
      dupB := 2
    }
    let server := AppFrame.Runner.HTTPServer.Server.withState appState
      |>.addRoute testStaticText.route
      |>.addRoute testDbText.route
      |>.addRoute testDbJson.route
    let (r0, r1, r2) ← match server.routes.toList with
      | [a, b, c] => pure (a, b, c)
      | _ => throw <| IO.userError s!"FAIL [http di]: expected 3 routes, got {server.routes.size}"

    let req0 : AppFrame.Runner.HTTPServer.Request := { method := "GET", path := "/test-static" }
    let res0 ← r0.handler server.state req0
    if res0.status != 200 || res0.body != "static-ok" then
      throw <| IO.userError s!"FAIL [http di static]: unexpected response {repr res0}"

    let req1 : AppFrame.Runner.HTTPServer.Request := { method := "GET", path := "/test-db-text" }
    let res1 ← r1.handler server.state req1
    if res1.status != 200 then
      throw <| IO.userError s!"FAIL [http di db text]: unexpected status {res1.status}"
    let dbTextRows ← parseRows "http di db text" res1.body
    if dbTextRows.size != 1 then
      throw <| IO.userError s!"FAIL [http di db text]: expected 1 row, got {dbTextRows.size}"

    let req2 : AppFrame.Runner.HTTPServer.Request := { method := "POST", path := "/test-db-json" }
    let res2 ← r2.handler server.state req2
    if res2.status != 200 then
      throw <| IO.userError s!"FAIL [http di db json]: unexpected status {res2.status}"
    match Lean.Json.parse res2.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http di db json]: invalid JSON '{res2.body}': {err}"
    | .ok j =>
      expectField "http di db json" j "label" (Lean.Json.str "runner-di")
      expectField "http di db json" j "method" (Lean.Json.str "POST")
      expectField "http di db json" j "path" (Lean.Json.str "/test-db-json")
      match j.getObjValAs? String "schema" with
      | .error err =>
        throw <| IO.userError s!"FAIL [http di db json]: missing schema: {err}"
      | .ok s =>
        if !s.startsWith "test_" then
          throw <| IO.userError s!"FAIL [http di db json]: expected test_ schema, got '{s}'"

    -- AppFrame.Runner.SQLx.TxNestable direct savepoint nesting & rollback
    let _ ← pool.execute "CREATE TABLE nest_test (id INT4 PRIMARY KEY, label TEXT NOT NULL)"
    pool.withTx fun outer => do
      let _ ← outer.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 1, .text "outer"]
      -- Sequential savepoint 1: commits
      outer.withTx fun sp1 => do
        let _ ← sp1.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 2, .text "sp1"]
        -- Nested savepoint 2: rolls back while sp1 keeps its row
        let mut sp2RolledBack := false
        try
          sp1.withTx fun sp2 => do
            let _ ← sp2.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 3, .text "sp2-abort"]
            throw <| IO.userError "abort sp2"
        catch _ =>
          sp2RolledBack := true
        if !sp2RolledBack then
          throw <| IO.userError "FAIL [TxNestable sp2]: expected exception"
      -- Sequential savepoint at depth 1 again: rolls back
      let mut sp1bRolledBack := false
      try
        outer.withTx fun sp1b => do
          let _ ← sp1b.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 4, .text "sp1b-abort"]
          throw <| IO.userError "abort sp1b"
      catch _ =>
        sp1bRolledBack := true
      if !sp1bRolledBack then
        throw <| IO.userError "FAIL [TxNestable sp1b]: expected exception"

    let nestRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
    if nestRows.size != 2 then
      throw <| IO.userError s!"FAIL [TxNestable direct]: expected 2 rows, got {nestRows.size}"
    expectCol "TxNestable direct 0" nestRows[0]! "id" (1 : Int32)
    expectCol "TxNestable direct 1" nestRows[1]! "id" (2 : Int32)

    -- Route taking AppFrame.Runner.SQLx.TxNestable on TestAppState (starts top-level transaction only when withTx is called)
    let txRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testTxInsert.route
    let _ ← pool.execute "DELETE FROM nest_test"
    let okRes ← txRoute.handler appState { method := "POST", path := "/test-tx-insert", body := "top-ok" }
    if okRes.status != 200 then
      throw <| IO.userError s!"FAIL [http tx top-ok]: unexpected status {okRes.status}"
    let mut topFailed := false
    try
      let _ ← txRoute.handler appState { method := "POST", path := "/test-tx-insert", body := "fail" }
    catch _ =>
      topFailed := true
    if !topFailed then
      throw <| IO.userError "FAIL [http tx top-fail]: expected exception"
    let topRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
    if topRows.size != 1 then
      throw <| IO.userError s!"FAIL [http tx top]: expected 1 committed row, got {topRows.size}"
    expectCol "http tx top" topRows[0]! "label" ("top-ok" : String)

    -- Route taking AppFrame.Runner.SQLx.TxNestable without calling withTx does NOT start a transaction
    let noTxRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testTxNoTx.route
    let _ ← pool.execute "DELETE FROM nest_test"
    let mut noTxFailed := false
    try
      let _ ← noTxRoute.handler appState { method := "POST", path := "/test-tx-no-tx", body := "fail" }
    catch _ =>
      noTxFailed := true
    if !noTxFailed then
      throw <| IO.userError "FAIL [http tx no-tx-fail]: expected exception"
    let noTxRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
    if noTxRows.size != 1 then
      throw <| IO.userError s!"FAIL [http tx no-tx]: expected 1 persisted row without tx, got {noTxRows.size}"
    expectCol "http tx no-tx" noTxRows[0]! "id" (200 : Int32)

    -- Same route on TestBatchState (uses outer TxNestable via savepoint, not Pool)
    let _ ← pool.execute "DELETE FROM nest_test"
    let batchRoute : AppFrame.Runner.HTTPServer.Route TestBatchState := testTxInsert.route
    pool.withTx fun outerTx => do
      let _ ← outerTx.execute "INSERT INTO nest_test (id, label) VALUES ($1, $2)" #[.int32 10, .text "batch-outer"]
      let batchState : TestBatchState := { db := pool, tx := outerTx }
      -- Failing handler rolls back only its savepoint, preserving outerTx's uncommitted row
      let mut innerFailed := false
      try
        let _ ← batchRoute.handler batchState { method := "POST", path := "/test-tx-insert", body := "fail" }
      catch _ =>
        innerFailed := true
      if !innerFailed then
        throw <| IO.userError "FAIL [http tx batch fail]: expected exception"
      -- Succeeding handler sees uncommitted outer row (id=10) and inserts id=100
      let batchOkRes ← batchRoute.handler batchState { method := "POST", path := "/test-tx-insert", body := "batch-ok" }
      let batchRows ← parseRows "http tx batch ok" batchOkRes.body
      if batchRows.size != 2 then
        throw <| IO.userError s!"FAIL [http tx batch ok]: expected 2 rows (outer + inner), got {batchRows.size}"
      expectField "http tx batch ok 0" batchRows[0]! "id" (Lean.toJson (10 : Int))
      expectField "http tx batch ok 1" batchRows[1]! "id" (Lean.toJson (100 : Int))

    let committedBatchRows ← pool.query "SELECT id, label FROM nest_test ORDER BY id"
    if committedBatchRows.size != 2 then
      throw <| IO.userError s!"FAIL [http tx batch committed]: expected 2 rows, got {committedBatchRows.size}"

    -- Outer rollback also rolls back inner savepoint-committed handler work
    let _ ← pool.execute "DELETE FROM nest_test"
    let mut outerRolledBack := false
    try
      pool.withTx fun outerTx => do
        let batchState : TestBatchState := { db := pool, tx := outerTx }
        let _ ← batchRoute.handler batchState { method := "POST", path := "/test-tx-insert", body := "will-rollback" }
        throw <| IO.userError "abort outer batch"
    catch _ =>
      outerRolledBack := true
    if !outerRolledBack then
      throw <| IO.userError "FAIL [http tx batch outer rollback]: expected exception"
    let afterOuterAbort ← pool.query "SELECT id FROM nest_test"
    if afterOuterAbort.size != 0 then
      throw <| IO.userError s!"FAIL [http tx batch after outer abort]: expected 0 rows, got {afterOuterAbort.size}"

    -- Direct non-HTTP AppFrame.Runner.State.WithState usage
    let directRows ← AppFrame.Runner.State.WithState.withState appState fun (tx : AppFrame.Runner.SQLx.TxNestable) => do
      tx.query "SELECT current_schema()::text AS schema"
    if directRows.size != 1 then
      throw <| IO.userError s!"FAIL [AppFrame.Runner.State.WithState direct]: expected 1 row, got {directRows.size}"

    -- http_route JSON input parsing + Validatable + DI
    let jsonInputRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testJsonInput.route
    let jsonOkRes ← jsonInputRoute.handler appState {
      method := "POST"
      path := "/test-json-input"
      body := "{\"id\": \"item-1\", \"content\": \"hello\"}"
    }
    if jsonOkRes.status != 200 then
      throw <| IO.userError s!"FAIL [http json ok]: expected 200, got {jsonOkRes.status}: {jsonOkRes.body}"
    match Lean.Json.parse jsonOkRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http json ok]: invalid JSON '{jsonOkRes.body}': {err}"
    | .ok j =>
      expectField "http json ok" j "id" (Lean.Json.str "item-1")
      expectField "http json ok" j "content" (Lean.Json.str "hello")
      match j.getObjValAs? String "schema" with
      | .error err =>
        throw <| IO.userError s!"FAIL [http json ok]: missing schema: {err}"
      | .ok s =>
        if !s.startsWith "test_" then
          throw <| IO.userError s!"FAIL [http json ok]: expected test_ schema, got '{s}'"

    -- Malformed JSON syntax -> 400
    let jsonSyntaxErrRes ← jsonInputRoute.handler appState {
      method := "POST"
      path := "/test-json-input"
      body := "{bad"
    }
    if jsonSyntaxErrRes.status != 400 then
      throw <| IO.userError s!"FAIL [http json syntax 400]: expected 400, got {jsonSyntaxErrRes.status}"
    match Lean.Json.parse jsonSyntaxErrRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http json syntax 400]: invalid JSON '{jsonSyntaxErrRes.body}': {err}"
    | .ok j =>
      expectField "http json syntax 400" j "error" (Lean.Json.str "invalid_json")
      match j.getObjValAs? String "message" with
      | .ok _ => pure ()
      | .error err => throw <| IO.userError s!"FAIL [http json syntax 400]: missing message: {err}"

    -- Wrong JSON shape -> 400
    let jsonShapeErrRes ← jsonInputRoute.handler appState {
      method := "POST"
      path := "/test-json-input"
      body := "{\"id\": 123}"
    }
    if jsonShapeErrRes.status != 400 then
      throw <| IO.userError s!"FAIL [http json shape 400]: expected 400, got {jsonShapeErrRes.status}"
    match Lean.Json.parse jsonShapeErrRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http json shape 400]: invalid JSON '{jsonShapeErrRes.body}': {err}"
    | .ok j =>
      expectField "http json shape 400" j "error" (Lean.Json.str "invalid_json")

    -- Validation failure -> 422 with structured ValidationError details
    let jsonValErrRes ← jsonInputRoute.handler appState {
      method := "POST"
      path := "/test-json-input"
      body := "{\"id\": \"\", \"content\": \"   \"}"
    }
    if jsonValErrRes.status != 422 then
      throw <| IO.userError s!"FAIL [http json validation 422]: expected 422, got {jsonValErrRes.status}"
    match Lean.Json.parse jsonValErrRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http json validation 422]: invalid JSON '{jsonValErrRes.body}': {err}"
    | .ok j =>
      expectField "http json validation 422" j "error" (Lean.Json.str "validation_failed")
      match j.getObjValAs? (Array AppFrame.Validation.ValidationError) "details" with
      | .error err =>
        throw <| IO.userError s!"FAIL [http json validation 422]: invalid details: {err}"
      | .ok details =>
        if details.size != 2 then
          throw <| IO.userError s!"FAIL [http json validation 422]: expected 2 errors, got {details.size}"
        if details[0]!.field != some "id" || details[1]!.field != some "content" then
          throw <| IO.userError s!"FAIL [http json validation 422]: unexpected error fields {repr details}"

    -- Direct RouteExt lifecycle stages (beforeValidation -> validate -> afterValidation -> handle)
    let routeExt : AppFrame.Runner.HTTPServer.RouteExt TestAppState TestCreateInput := {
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
    if trBefore.status != 401 || trBefore.body != "blocked-before" then
      throw <| IO.userError s!"FAIL [RouteExt beforeValidation]: {repr trBefore}"
    let trValErr ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"\",\"content\":\"x\"}" }
    if trValErr.status != 422 then
      throw <| IO.userError s!"FAIL [RouteExt validate]: {repr trValErr}"
    let trAfter ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"forbidden\",\"content\":\"x\"}" }
    if trAfter.status != 403 || trAfter.body != "blocked-after" then
      throw <| IO.userError s!"FAIL [RouteExt afterValidation]: {repr trAfter}"
    let trOk ← tr.handler appState { method := "POST", path := "/route-ext-direct", body := "{\"id\":\"ok-1\",\"content\":\"x\"}" }
    if trOk.status != 200 || trOk.body != "ok:runner-di:ok-1" then
      throw <| IO.userError s!"FAIL [RouteExt handle]: {repr trOk}"

    -- Request.queryParams / Request.queryParam URL decoding
    let qReq : AppFrame.Runner.HTTPServer.Request := {
      method := "GET"
      path := "/q"
      query := "a=hello+world&b=foo%20bar%3Dbaz&utf8=%C3%A4"
    }
    if qReq.queryParam "a" != some "hello world" then
      throw <| IO.userError s!"FAIL [queryParam a]: {repr (qReq.queryParam "a")}"
    if qReq.queryParam "b" != some "foo bar=baz" then
      throw <| IO.userError s!"FAIL [queryParam b]: {repr (qReq.queryParam "b")}"
    if qReq.queryParam "utf8" != some "ä" then
      throw <| IO.userError s!"FAIL [queryParam utf8]: {repr (qReq.queryParam "utf8")}"
    if qReq.queryParam "missing" != none then
      throw <| IO.userError s!"FAIL [queryParam missing]: {repr (qReq.queryParam "missing")}"

    -- @[http_query_param] typed extraction + validation
    let queryRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testQueryInput.route
    let queryOkRes ← queryRoute.handler appState {
      method := "GET"
      path := "/test-query-input"
      query := "q=hello+lean&tag=v1"
    }
    if queryOkRes.status != 200 || queryOkRes.body != "\"query:hello lean:v1\"" then
      throw <| IO.userError s!"FAIL [http query ok]: {repr queryOkRes}"

    let queryMissingRes ← queryRoute.handler appState {
      method := "GET"
      path := "/test-query-input"
      query := ""
    }
    if queryMissingRes.status != 400 then
      throw <| IO.userError s!"FAIL [http query missing 400]: expected 400, got {queryMissingRes.status}"
    match Lean.Json.parse queryMissingRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http query missing 400]: invalid JSON '{queryMissingRes.body}': {err}"
    | .ok j =>
      expectField "http query missing 400" j "error" (Lean.Json.str "invalid_query")

    let queryValErrRes ← queryRoute.handler appState {
      method := "GET"
      path := "/test-query-input"
      query := "q=%20%20"
    }
    if queryValErrRes.status != 422 then
      throw <| IO.userError s!"FAIL [http query validation 422]: expected 422, got {queryValErrRes.status}"
    match Lean.Json.parse queryValErrRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http query validation 422]: invalid JSON '{queryValErrRes.body}': {err}"
    | .ok j =>
      expectField "http query validation 422" j "error" (Lean.Json.str "validation_failed")

    -- Reversed attribute order
    let queryRevRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testQueryReversed.route
    let queryRevRes ← queryRevRoute.handler appState {
      method := "GET"
      path := "/test-query-reversed"
      query := "q=ok"
    }
    if queryRevRes.status != 200 || queryRevRes.body != "\"query-rev:ok\"" then
      throw <| IO.userError s!"FAIL [http query reversed]: {repr queryRevRes}"

    -- Mixing http_query_param + http_body_param + DI
    let queryAndBodyRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testQueryAndBody.route
    let qbRes ← queryAndBodyRoute.handler appState {
      method := "POST"
      path := "/test-query-and-body"
      query := "q=search"
      body := "{\"id\":\"b1\",\"content\":\"ok\"}"
    }
    if qbRes.status != 200 then
      throw <| IO.userError s!"FAIL [http query+body]: expected 200, got {qbRes.status}: {qbRes.body}"
    match Lean.Json.parse qbRes.body with
    | .error err =>
      throw <| IO.userError s!"FAIL [http query+body]: invalid JSON '{qbRes.body}': {err}"
    | .ok j =>
      expectField "http query+body" j "q" (Lean.Json.str "search")
      expectField "http query+body" j "id" (Lean.Json.str "b1")

    -- http_body_param on a `text` route
    let textBodyRoute : AppFrame.Runner.HTTPServer.Route TestAppState := testTextBody.route
    let textBodyRes ← textBodyRoute.handler appState {
      method := "POST"
      path := "/test-text-body"
      body := "{\"id\":\"t1\",\"content\":\"hello\"}"
    }
    if textBodyRes.status != 200 || textBodyRes.body != "text-body:t1:hello" then
      throw <| IO.userError s!"FAIL [http text body]: {repr textBodyRes}"

    -- Non-attribute RouteExt.text / RouteExt.json builders
    let plainTextExt : AppFrame.Runner.HTTPServer.RouteExt TestAppState Unit :=
      AppFrame.Runner.HTTPServer.RouteExt.text "GET" "/plain-text" ("plain-ok" : String)
    let plainTextRes ← plainTextExt.toHandler appState { method := "GET", path := "/plain-text" }
    if plainTextRes.status != 200 || plainTextRes.body != "plain-ok" then
      throw <| IO.userError s!"FAIL [RouteExt.text 0-arg]: {repr plainTextRes}"

    let plainJsonExt : AppFrame.Runner.HTTPServer.RouteExt TestAppState TestCreateInput :=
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
    if plainJsonDenied.status != 403 || plainJsonDenied.body != "denied" then
      throw <| IO.userError s!"FAIL [RouteExt.json afterValidation]: {repr plainJsonDenied}"
    let plainJsonOk ← plainJsonExt.toHandler appState {
      method := "POST"
      path := "/plain-json"
      body := "{\"id\":\"p1\",\"content\":\"x\"}"
    }
    if plainJsonOk.status != 200 || plainJsonOk.body != "\"plain:p1\"" then
      throw <| IO.userError s!"FAIL [RouteExt.json ok]: {repr plainJsonOk}"

    let plainQueryBodyExt : AppFrame.Runner.HTTPServer.RouteExt TestAppState (TestQueryInput × TestCreateInput) :=
      AppFrame.Runner.HTTPServer.RouteExt.json "POST" "/plain-qb"
        (fun (q : AppFrame.Runner.HTTPServer.Query TestQueryInput) (b : AppFrame.Runner.HTTPServer.Body TestCreateInput) =>
          s!"{q.val.q}:{b.val.id}")
    let plainQbRes ← plainQueryBodyExt.toHandler appState {
      method := "POST"
      path := "/plain-qb"
      query := "q=hello"
      body := "{\"id\":\"b2\",\"content\":\"ok\"}"
    }
    if plainQbRes.status != 200 || plainQbRes.body != "\"hello:b2\"" then
      throw <| IO.userError s!"FAIL [RouteExt.json Query+Body]: {repr plainQbRes}"

    -- Route metadata & Batching tests
    let rStatic : AppFrame.Runner.HTTPServer.Route TestBatchState := testStaticText.route
    let rPoolOnly : AppFrame.Runner.HTTPServer.Route TestBatchState := testDbText.route
    let rTxOnly : AppFrame.Runner.HTTPServer.Route TestBatchState := batchTxInsert.route
    let rCustomOp : AppFrame.Runner.HTTPServer.Route TestBatchState := batchTxInsertCustom.route
    let rNoBatch : AppFrame.Runner.HTTPServer.Route TestBatchState := batchNotBatchable.route
    let rNoTx : AppFrame.Runner.HTTPServer.Route TestBatchState := batchNotTransactional.route
    let rPoolAndTx : AppFrame.Runner.HTTPServer.Route TestBatchState := batchPoolAndTx.route
    let rEcho : AppFrame.Runner.HTTPServer.Route TestBatchState := batchEcho.route
    let rInnerTx : AppFrame.Runner.HTTPServer.Route TestBatchState := batchInnerTx.route
    let rThrow : AppFrame.Runner.HTTPServer.Route TestBatchState := batchThrow.route

    if rStatic.operationId != some "testStaticText" || !rStatic.batchable || rStatic.transactional then
      throw <| IO.userError s!"FAIL [route meta static]: op={repr rStatic.operationId} b={rStatic.batchable} tx={rStatic.transactional}"
    if rPoolOnly.transactional then
      throw <| IO.userError "FAIL [route meta poolOnly]: expected transactional = false"
    if !rTxOnly.transactional || rTxOnly.operationId != some "batchTxInsert" then
      throw <| IO.userError s!"FAIL [route meta txOnly]: op={repr rTxOnly.operationId} tx={rTxOnly.transactional}"
    if rCustomOp.operationId != some "customInsert" || !rCustomOp.transactional then
      throw <| IO.userError s!"FAIL [route meta customOp]: op={repr rCustomOp.operationId} tx={rCustomOp.transactional}"
    if rNoBatch.batchable then
      throw <| IO.userError "FAIL [route meta noBatch]: expected batchable = false"
    if rNoTx.transactional then
      throw <| IO.userError "FAIL [route meta noTx]: expected transactional = false"
    if rPoolAndTx.transactional then
      throw <| IO.userError "FAIL [route meta poolAndTx]: expected transactional = false"

    -- Duplicate operationId rejected at withBatching
    let dupServer := AppFrame.Runner.HTTPServer.Server.withState ({ db := pool, tx := AppFrame.Runner.SQLx.TxNestable.fromPool pool } : TestBatchState)
      |>.addRoute rTxOnly
      |>.addRoute (rStatic.withOperationId "batchTxInsert")
    let mut dupRejected := false
    try
      let _ ← dupServer.withBatching "/api/batch"
    catch _ =>
      dupRejected := true
    if !dupRejected then
      throw <| IO.userError "FAIL [batch dup operationId]: expected error"

    -- Helper transactional route returning HTTP 400
    let rFail400 : AppFrame.Runner.HTTPServer.Route TestBatchState :=
      { method := "POST"
        path := "/batch/fail400"
        operationId := some "batchFail400"
        batchable := true
        transactional := true
        handler := fun _ _ => pure (AppFrame.Runner.HTTPServer.Response.text "bad-400" (status := 400)) }

    let batchInitState : TestBatchState := { db := pool, tx := AppFrame.Runner.SQLx.TxNestable.fromPool pool }
    let batchedServer ← AppFrame.Runner.HTTPServer.Server.withState batchInitState
      |>.addRoute rStatic
      |>.addRoute rPoolOnly
      |>.addRoute rTxOnly
      |>.addRoute rCustomOp
      |>.addRoute rNoBatch
      |>.addRoute rNoTx
      |>.addRoute rPoolAndTx
      |>.addRoute rEcho
      |>.addRoute rInnerTx
      |>.addRoute rThrow
      |>.addRoute rFail400
      |>.withBatching "/$batch" { maxOperations := 10, maxTransactionDepth := 3 }

    let some batchRoute := batchedServer.routes.find? (fun r => r.path == "/$batch")
      | throw <| IO.userError "FAIL [withBatching]: missing /$batch route"
    if batchRoute.batchable || batchRoute.transactional || batchRoute.operationId != some "batch" then
      throw <| IO.userError "FAIL [withBatching]: /$batch metadata incorrect"

    let callBatch (body : String) (headers : Array AppFrame.Runner.HTTPServer.Header := #[]) :=
      batchRoute.handler batchInitState {
        method := "POST"
        path := "/$batch"
        headers
        body
      }

    -- Validation errors -> 400
    for (label, payload) in [
      ("empty", "[]"),
      ("dup-id", "[{\"id\":\"d\",\"operationId\":\"testStaticText\"},{\"id\":\"d\",\"operationId\":\"testStaticText\"}]"),
      ("unknown-op", "[{\"operationId\":\"doesNotExist\"}]"),
      ("not-batchable", "[{\"operationId\":\"batchNotBatchable\"}]"),
      ("recursive-batch", "[{\"operationId\":\"batch\"}]"),
      ("non-tx-in-tx", "[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"testStaticText\"}]}]"),
      ("not-tx-attr-in-tx", "[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchNotTransactional\"}]}]"),
      ("pool-and-tx-in-tx", "[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchPoolAndTx\"}]}]"),
      ("empty-tx", "[{\"kind\":\"transaction\",\"operations\":[]}]"),
      ("depth-exceeded", "[{\"kind\":\"transaction\",\"operations\":[{\"kind\":\"transaction\",\"operations\":[{\"kind\":\"transaction\",\"operations\":[{\"kind\":\"transaction\",\"operations\":[{\"operationId\":\"batchTxInsert\",\"body\":{\"id\":1,\"label\":\"x\"}}]}]}]}]}]"),
      ("max-ops-exceeded", "[{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"},{\"operationId\":\"testStaticText\"}]")
    ] do
      let res ← callBatch payload
      if res.status != 400 then
        throw <| IO.userError s!"FAIL [batch validation {label}]: expected 400, got {res.status}: {res.body}"

    -- Header, query, and body forwarding
    let echoRes ← callBatch
      "[{\"id\":\"e1\",\"operationId\":\"batchEcho\",\"query\":\"?q=hi\",\"body\":{\"id\":1,\"label\":\"ok\"}}]"
      #[("authorization", "Bearer tok-123"), ("host", "evil.example")]
    if echoRes.status != 200 then
      throw <| IO.userError s!"FAIL [batch echo]: expected 200, got {echoRes.status}: {echoRes.body}"
    match Lean.Json.parse echoRes.body with
    | .ok (.arr #[item0]) =>
      let b ← match item0.getObjVal? "body" with | .ok b => pure b | .error e => throw <| IO.userError e
      expectField "batch echo auth" b "auth" (Lean.Json.str "Bearer tok-123")
      expectField "batch echo q" b "q" (Lean.Json.str "hi")
      expectField "batch echo label" b "label" (Lean.Json.str "ok")
    | _ => throw <| IO.userError s!"FAIL [batch echo parse]: {echoRes.body}"

    -- Standalone + transaction commit + internal tx.withTx
    let _ ← pool.execute "DELETE FROM nest_test"
    let commitPayload := "[
      {\"id\":\"s1\",\"operationId\":\"testStaticText\"},
      {\"id\":\"tx1\",\"kind\":\"transaction\",\"operations\":[
        {\"id\":\"i1\",\"operationId\":\"batchTxInsert\",\"body\":{\"id\":1,\"label\":\"one\"}},
        {\"id\":\"i2\",\"operationId\":\"customInsert\",\"body\":{\"id\":2,\"label\":\"two\"}},
        {\"id\":\"i3\",\"operationId\":\"batchInnerTx\",\"body\":{\"id\":3,\"label\":\"three\"}}
      ]}
    ]"
    let commitRes ← callBatch commitPayload
    if commitRes.status != 200 then
      throw <| IO.userError s!"FAIL [batch commit]: expected 200, got {commitRes.status}: {commitRes.body}"
    match Lean.Json.parse commitRes.body with
    | .ok (.arr #[rS1, rTx1]) =>
      expectField "batch commit s1" rS1 "status" (Lean.toJson (200 : Int))
      expectField "batch commit tx1" rTx1 "committed" (Lean.Json.bool true)
    | _ => throw <| IO.userError s!"FAIL [batch commit parse]: {commitRes.body}"
    let committedRows ← pool.query "SELECT id FROM nest_test ORDER BY id"
    if committedRows.size != 3 then
      throw <| IO.userError s!"FAIL [batch commit rows]: expected 3 rows, got {committedRows.size}"

    -- Transaction rollback on >= 400 (and 500 exception) without stopping next top-level entry
    let _ ← pool.execute "DELETE FROM nest_test"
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
    if rbRes.status != 200 then
      throw <| IO.userError s!"FAIL [batch rollback]: expected 200, got {rbRes.status}: {rbRes.body}"
    match Lean.Json.parse rbRes.body with
    | .ok (.arr #[rFail400, rFailEx, rKept]) =>
      expectField "batch rb 400" rFail400 "committed" (Lean.Json.bool false)
      expectField "batch rb ex" rFailEx "committed" (Lean.Json.bool false)
      expectField "batch rb kept" rKept "status" (Lean.toJson (200 : Int))
    | _ => throw <| IO.userError s!"FAIL [batch rollback parse]: {rbRes.body}"
    let rbRows ← pool.query "SELECT id FROM nest_test ORDER BY id"
    if rbRows.size != 1 then
      throw <| IO.userError s!"FAIL [batch rb rows]: expected 1 row (id=14), got {rbRows.size}"
    expectCol "batch rb row 0" rbRows[0]! "id" (14 : Int32)

    -- Nested savepoint rollback: abortParentOnFailure = false (default) vs true
    let _ ← pool.execute "DELETE FROM nest_test"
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
    if nestedDefRes.status != 200 then
      throw <| IO.userError s!"FAIL [batch nested default]: {nestedDefRes.status}: {nestedDefRes.body}"
    match Lean.Json.parse nestedDefRes.body with
    | .ok (.arr #[outerRes]) =>
      expectField "batch nested outer" outerRes "committed" (Lean.Json.bool true)
    | _ => throw <| IO.userError s!"FAIL [batch nested default parse]: {nestedDefRes.body}"
    let nestedRows ← pool.query "SELECT id FROM nest_test ORDER BY id"
    if nestedRows.size != 2 then
      throw <| IO.userError s!"FAIL [batch nested default rows]: expected 2 rows (20, 22), got {nestedRows.size}"
    expectCol "batch nested row 0" nestedRows[0]! "id" (20 : Int32)
    expectCol "batch nested row 1" nestedRows[1]! "id" (22 : Int32)

    let _ ← pool.execute "DELETE FROM nest_test"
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
    if nestedAbortRes.status != 200 then
      throw <| IO.userError s!"FAIL [batch nested abort]: {nestedAbortRes.status}: {nestedAbortRes.body}"
    match Lean.Json.parse nestedAbortRes.body with
    | .ok (.arr #[outerRes]) =>
      expectField "batch nested abort outer" outerRes "committed" (Lean.Json.bool false)
    | _ => throw <| IO.userError s!"FAIL [batch nested abort parse]: {nestedAbortRes.body}"
    let nestedAbortRows ← pool.query "SELECT id FROM nest_test ORDER BY id"
    if nestedAbortRows.size != 0 then
      throw <| IO.userError s!"FAIL [batch nested abort rows]: expected 0 rows, got {nestedAbortRows.size}"

  -- Two concurrent isolated pools in the same process
  let urlA ← AppFrame.Runner.PgtestServer.start
  let urlB ← AppFrame.Runner.PgtestServer.start
  AppFrame.Runner.SQLx.withPool urlA fun poolA =>
    AppFrame.Runner.SQLx.withPool urlB fun poolB => do
      let _ ← poolA.execute "CREATE TABLE only_in_a (id INT4)"
      let regRows ← poolB.query "SELECT to_regclass('only_in_a')::text AS tbl"
      if regRows.size != 1 then
        throw <| IO.userError s!"FAIL [isolated pools]: expected 1 row, got {regRows.size}"
      expectCol "isolated pools" regRows[0]! "tbl" (none : Option String)

  IO.println "Runner tests passed."
