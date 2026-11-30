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
  SQLx.init url

  -- Basic query without parameters
  let basicJson ← SQLx.query "SELECT 1 AS one, 'hello' AS greeting, true AS flag, NULL::text AS empty"
  let basicRows ← parseRows "basic" basicJson
  if basicRows.size != 1 then
    throw <| IO.userError s!"FAIL [basic]: expected 1 row, got {basicRows.size}"
  let row0 := basicRows[0]!
  expectField "basic" row0 "one" (Lean.toJson (1 : Int))
  expectField "basic" row0 "greeting" (Lean.Json.str "hello")
  expectField "basic" row0 "flag" (Lean.Json.bool true)
  expectField "basic" row0 "empty" Lean.Json.null

  -- Verify isolated schema from search_path
  let schemaJson ← SQLx.query "SELECT current_schema()::text AS schema"
  let schemaRows ← parseRows "schema" schemaJson
  if schemaRows.size != 1 then
    throw <| IO.userError s!"FAIL [schema]: expected 1 row, got {schemaRows.size}"
  match schemaRows[0]!.getObjValAs? String "schema" with
  | .error err =>
    throw <| IO.userError s!"FAIL [schema]: missing/invalid 'schema': {err}"
  | .ok schema =>
    if !schema.startsWith "test_" then
      throw <| IO.userError s!"FAIL [schema]: expected schema starting with 'test_', got '{schema}'"

  -- Parameterized round-trip in the isolated schema (no manual cleanup needed)
  let _ ← SQLx.query "CREATE TABLE sqlx_runner_test (id INT4 PRIMARY KEY, name TEXT NOT NULL)"

  let insertedJson ← SQLx.query
    "INSERT INTO sqlx_runner_test (id, name) VALUES ($1::int4, $2) RETURNING id, name"
    #["42", "widget"]
  let insertedRows ← parseRows "insert" insertedJson
  if insertedRows.size != 1 then
    throw <| IO.userError s!"FAIL [insert]: expected 1 row, got {insertedRows.size}"
  expectField "insert" insertedRows[0]! "id" (Lean.toJson (42 : Int))
  expectField "insert" insertedRows[0]! "name" (Lean.Json.str "widget")

  let selectedJson ← SQLx.query
    "SELECT id, name FROM sqlx_runner_test WHERE name = $1"
    #["widget"]
  let selectedRows ← parseRows "select" selectedJson
  if selectedRows.size != 1 then
    throw <| IO.userError s!"FAIL [select]: expected 1 row, got {selectedRows.size}"
  expectField "select" selectedRows[0]! "id" (Lean.toJson (42 : Int))
  expectField "select" selectedRows[0]! "name" (Lean.Json.str "widget")

  IO.println "Runner tests passed."
