module

import AppFrame.Postgres
import AppFrame.SQLx
import AppFrame.FFI.PgtestServer

open AppFrame

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => FFI.PgtestServer.start
  SQLx.withPool url (target := .postgres) fun pool => do
    let rows ← pool.query
      "SELECT $1 AS greeting, current_schema()::text AS schema"
      #[.text "Hello from SQLx!"]
    IO.println (Lean.toJson rows |>.compress)
