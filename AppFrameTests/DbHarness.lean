module

public import Lean.Data.Json
public import AppFrame.Postgres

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

public def expectCol [AppFrame.Postgres.FromSqlValue α] [BEq α]
    (label : String) (row : AppFrame.Postgres.SqlRow) (col : String) (expected : α) : IO Unit := do
  match (row.get col : Except String α) with
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: column '{col}' decode error: {err}"
  | .ok actual =>
    if actual != expected then
      throw <| IO.userError s!"FAIL [{label}]: column '{col}' value mismatch (got {repr (row.getRaw? col)})"

end AppFrameTests.DbHarness
