import Lean.Data.Json
import AppFrame.Runner.SQLx
import AppFrame.Runner.PgtestServer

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

def main : IO Unit := do
  let url ← PgtestServer.start
  SQLx.withPool url (config := { maxConnections := 4, minConnections := 1 }) fun pool => do
    -- Basic query without parameters
    let basicJson ← pool.query "SELECT 1 AS one, 'hello' AS greeting, true AS flag, NULL::text AS empty"
    let basicRows ← parseRows "basic" basicJson
    if basicRows.size != 1 then
      throw <| IO.userError s!"FAIL [basic]: expected 1 row, got {basicRows.size}"
    let row0 := basicRows[0]!
    expectField "basic" row0 "one" (Lean.toJson (1 : Int))
    expectField "basic" row0 "greeting" (Lean.Json.str "hello")
    expectField "basic" row0 "flag" (Lean.Json.bool true)
    expectField "basic" row0 "empty" Lean.Json.null

    -- Verify isolated schema from search_path
    let schemaJson ← pool.query "SELECT current_schema()::text AS schema"
    let schemaRows ← parseRows "schema" schemaJson
    if schemaRows.size != 1 then
      throw <| IO.userError s!"FAIL [schema]: expected 1 row, got {schemaRows.size}"
    match schemaRows[0]!.getObjValAs? String "schema" with
    | .error err =>
      throw <| IO.userError s!"FAIL [schema]: missing/invalid 'schema': {err}"
    | .ok schema =>
      if !schema.startsWith "test_" then
        throw <| IO.userError s!"FAIL [schema]: expected schema starting with 'test_', got '{schema}'"

    -- Typed SqlParam binds without SQL casts & extended column decoding
    let _ ← pool.execute
      "CREATE TABLE sqlx_runner_test (
        id INT4 PRIMARY KEY,
        big INT8 NOT NULL,
        flag BOOL NOT NULL,
        ratio FLOAT8 NOT NULL,
        amount NUMERIC(10, 2) NOT NULL,
        name TEXT NOT NULL,
        note TEXT,
        uid UUID NOT NULL,
        created_at TIMESTAMPTZ NOT NULL,
        meta JSONB NOT NULL,
        tags TEXT[] NOT NULL,
        nums INT4[] NOT NULL,
        dur INTERVAL NOT NULL
      )"

    let sampleUuid := "01950000-0000-7000-8000-000000000001"
    let sampleTs := "2026-11-30T12:00:00Z"
    let sampleJson := Lean.Json.mkObj [("k", Lean.Json.str "v")]
    let insertedJson ← pool.query
      "INSERT INTO sqlx_runner_test (id, big, flag, ratio, amount, name, note, uid, created_at, meta, tags, nums, dur)
       VALUES ($1, $2, $3, $4, 12.34, $5, $6, $7, $8, $9, ARRAY['a', 'b'], ARRAY[10, 20], INTERVAL '2 days 03:00:00')
       RETURNING id, big, flag, ratio, amount, name, note, uid, meta, tags, nums, dur"
      #[
        .int32 42,
        .int64 9000000000,
        .bool true,
        .float64 1.5,
        .text "widget",
        .null,
        .uuid sampleUuid,
        .timestamptz sampleTs,
        .jsonb sampleJson
      ]
    let insertedRows ← parseRows "insert" insertedJson
    if insertedRows.size != 1 then
      throw <| IO.userError s!"FAIL [insert]: expected 1 row, got {insertedRows.size}"
    let ins := insertedRows[0]!
    expectField "insert" ins "id" (Lean.toJson (42 : Int))
    expectField "insert" ins "big" (Lean.toJson (9000000000 : Int))
    expectField "insert" ins "flag" (Lean.Json.bool true)
    expectField "insert" ins "amount" (Lean.Json.str "12.34")
    expectField "insert" ins "name" (Lean.Json.str "widget")
    expectField "insert" ins "note" Lean.Json.null
    expectField "insert" ins "uid" (Lean.Json.str sampleUuid)
    expectField "insert" ins "meta" sampleJson
    expectField "insert" ins "tags" (Lean.Json.arr #[Lean.Json.str "a", Lean.Json.str "b"])
    expectField "insert" ins "nums" (Lean.Json.arr #[Lean.toJson (10 : Int), Lean.toJson (20 : Int)])
    expectField "insert" ins "dur" (Lean.Json.mkObj [
      ("months", Lean.toJson (0 : Int)),
      ("days", Lean.toJson (2 : Int)),
      ("microseconds", Lean.toJson (10800000000 : Int))
    ])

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

    let txRows ← parseRows "tx select" (← pool.query "SELECT id, label FROM tx_test ORDER BY id")
    if txRows.size != 1 then
      throw <| IO.userError s!"FAIL [tx select]: expected 1 committed row, got {txRows.size}"
    expectField "tx select" txRows[0]! "id" (Lean.toJson (1 : Int))
    expectField "tx select" txRows[0]! "label" (Lean.Json.str "committed")

  -- Two concurrent isolated pools in the same process
  let urlA ← PgtestServer.start
  let urlB ← PgtestServer.start
  SQLx.withPool urlA fun poolA =>
    SQLx.withPool urlB fun poolB => do
      let _ ← poolA.execute "CREATE TABLE only_in_a (id INT4)"
      let regRows ← parseRows "isolated pools" (← poolB.query "SELECT to_regclass('only_in_a')::text AS tbl")
      if regRows.size != 1 then
        throw <| IO.userError s!"FAIL [isolated pools]: expected 1 row, got {regRows.size}"
      expectField "isolated pools" regRows[0]! "tbl" Lean.Json.null

  IO.println "Runner tests passed."
