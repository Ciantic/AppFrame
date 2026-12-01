module

import AppFrame.Runner
import AppFrame.Runner.PgtestServer

open AppFrame
open AppFrame.Runner

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => PgtestServer.start
  SQLx.withPool url fun pool => do
    let json ← pool.query
      "SELECT $1 AS greeting, current_schema()::text AS schema"
      #[.text "Hello from SQLx!"]
    IO.println json
