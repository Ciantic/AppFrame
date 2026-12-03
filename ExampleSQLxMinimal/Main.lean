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
    let rows ← pool.query
      "SELECT $1 AS greeting, current_schema()::text AS schema"
      #[Postgres.toSqlParam "Hello from SQLx!"]
    IO.println (Lean.toJson rows |>.compress)
