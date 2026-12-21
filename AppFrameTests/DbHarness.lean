module

public import Lean.Data.Json
public import AppFrame.Sql
public import AppFrame.Planning
public import AppFrame.Db
import AppFrame.Postgres
import AppFrame.Sqlite

namespace AppFrameTests.DbHarness

public def parseRows (label : String) (jsonStr : String) : IO (Array Lean.Json) := do
  match Lean.Json.parse jsonStr with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: invalid JSON '{jsonStr}': {err}"
  | .ok j =>
    match j with
    | .arr rows => return rows
    | _ => throw <| IO.userError s!"FAIL [{label}]: expected JSON array, got {j.compress}"

public def expectField (label : String) (row : Lean.Json) (key : String) (expected : Lean.Json) : IO Unit := do
  match row.getObjVal? key with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: missing field '{key}': {err}"
  | .ok actual =>
    if actual != expected then
      throw <| IO.userError s!"FAIL [{label}]: field '{key}' expected {expected.compress}, got {actual.compress}"

public def expectCol (b : AppFrame.Sql.Backend) [AppFrame.Sql.SqlColumn b α] [BEq α]
    (label : String) (row : AppFrame.Sql.SqlRow) (col : String) (expected : α) : IO Unit := do
  match (AppFrame.Sql.SqlRow.get b row col : Except String α) with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: column '{col}' decode error: {err}"
  | .ok actual =>
    if actual != expected then
      throw <| IO.userError s!"FAIL [{label}]: column '{col}' value mismatch (got {repr (row.getRaw? col)})"

/-- Drop and recreate `tables` on `db` using the backend-appropriate DDL. -/
public def resetTables {b : AppFrame.Sql.Backend} (db : AppFrame.Db b) (tables : List AppFrame.Sql.TableSchema) : IO Unit := do
  if b == .sqlite then
    let _ ← db.execute "PRAGMA foreign_keys = OFF"
  try
    for t in tables.reverse do
      let dropSql :=
        match b with
        | .postgres => s!"DROP TABLE IF EXISTS \"{t.name}\" CASCADE"
        | _ => s!"DROP TABLE IF EXISTS \"{t.name}\""
      let _ ← db.execute dropSql
  finally
    if b == .sqlite then
      let _ ← db.execute "PRAGMA foreign_keys = ON"
  let stmts ←
    match AppFrame.Planning.emitSchemaStatements db.target tables with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"resetTables DDL error: {err}"
  for stmt in stmts do
    let _ ← db.execute stmt

end AppFrameTests.DbHarness
