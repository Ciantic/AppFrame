module

import AppFrame.Runner
import AppFrame.Runner.PgtestServer

open AppFrame
open AppFrame.Runner

structure AppState where
  db : SQLx.Pool
  tx : SQLx.TxNestable
  deriving State.FromState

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
def exampleQueryViaPool (pool : SQLx.Pool) : IO String := do
  let rows ← pool.query
    "SELECT $1 AS greeting, current_schema()::text AS schema"
    #[Postgres.toSqlParam "Hello from HTTP + SQLx.Pool!"]
  return Lean.toJson rows |>.compress

-- Demonstrating derived dependency injection (SQLx.TxNestable is derived from Pool)
@[http_route text get "/example-query-tx"]
def exampleQueryViaTx (tx : SQLx.TxNestable) : IO String := do
  let rows ← tx.query
    "SELECT $1 AS greeting, current_schema()::text AS schema"
    #[Postgres.toSqlParam "Hello from HTTP + SQLx.TxNestable!"]
  return Lean.toJson rows |>.compress

-- Dependency injection and request parameter
@[http_route get "/db-info"]
def dbInfo (req : HTTPServer.Request) (pool : SQLx.Pool) : IO DbInfo := do
  let rows ← pool.query "SELECT current_schema()::text AS schema"
  let schema :=
    match rows[0]? with
    | some row => (row.get "schema" : Except String String) |>.toOption |>.getD "unknown"
    | none => "unknown"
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
    let server := HTTPServer.Server.withState state
      |>.addRoute health.route
      |>.addRoute exampleQueryViaPool.route
      |>.addRoute exampleQueryViaTx.route
      |>.addRoute dbInfo.route
    server.serve addr
