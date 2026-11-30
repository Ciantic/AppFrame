import AppFrame.Runner
import AppFrame.Runner.PgtestServer

def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => PgtestServer.start
  SQLx.init url
  let json ← SQLx.query
    "SELECT $1 AS greeting, current_schema()::text AS schema"
    #["Hello from SQLx!"]
  IO.println json
