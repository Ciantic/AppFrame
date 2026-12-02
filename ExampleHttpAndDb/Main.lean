module

import AppFrame.Runner
import AppFrame.Runner.PgtestServer

open AppFrame
open AppFrame.Runner

structure AppState where
  db : SQLx.Pool
  tx : SQLx.TxNestable
  deriving State.FromState, SQLx.WithTxNestable

structure DbInfo where
  greeting : String
  schema : String
  method : String
  path : String
  deriving Lean.ToJson

@[http_route text get "/health"]
def health : String :=
  "ok"

-- Demonstrating direct dependency injection from AppState
@[http_route text get "/example-query-pool"]
def exampleQueryViaPool (pool : SQLx.Pool) : IO String :=
  pool.query
    "SELECT $1 AS greeting, current_schema()::text AS schema"
    #[.text "Hello from HTTP + SQLx.Pool!"]

-- Demonstrating derived dependency injection (SQLx.TxNestable is derived from Pool)
@[http_route text get "/example-query-tx"]
def exampleQueryViaTx (tx : SQLx.TxNestable) : IO String :=
  tx.query
    "SELECT $1 AS greeting, current_schema()::text AS schema"
    #[.text "Hello from HTTP + SQLx.TxNestable!"]

-- Dependency injection and request parameter
@[http_route get "/db-info"]
def dbInfo (req : HTTPServer.Request) (pool : SQLx.Pool) : IO DbInfo := do
  let raw ← pool.query "SELECT current_schema()::text AS schema"
  let schema :=
    match Lean.Json.parse raw with
    | .ok (.arr rows) =>
      match rows[0]? with
      | some row => row.getObjValAs? String "schema" |>.toOption |>.getD "unknown"
      | none => "unknown"
    | _ => "unknown"
  pure {
    greeting := "Hello from HTTP + SQLx!"
    schema
    method := req.method
    path := req.path
  }

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => PgtestServer.start
  SQLx.withPool url fun pool => do
    let state : AppState := { db := pool, tx := SQLx.TxNestable.fromPool pool }
    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println s!"  GET http://{addr}/health"
    IO.println s!"  GET http://{addr}/example-query-pool"
    IO.println s!"  GET http://{addr}/example-query-tx"
    IO.println s!"  GET http://{addr}/db-info"
    IO.println s!"  POST http://{addr}/api/batch"
    let server ← HTTPServer.Server.withState state
      |>.addRoute health.route
      |>.addRoute exampleQueryViaPool.route
      |>.addRoute exampleQueryViaTx.route
      |>.addRoute dbInfo.route
      |>.withBatching
    server.serve addr
