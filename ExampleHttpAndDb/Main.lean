module

import AppFrame.State
import AppFrame.HTTP
import AppFrame.Payload
import AppFrame.Postgres
import AppFrame.SQLx
import AppFrame.FFI.PgtestServer

open AppFrame

structure AppState where
  db : AppFrame.Db .postgres
  deriving State.Stateful

structure DbInfo where
  greeting : String
  schema : String
  method : String
  path : String
  deriving Payload

@[http_route text get "/health"]
def health : String :=
  "ok"

-- Demonstrating direct dependency injection from AppState: `db` is either the pool or the
-- transaction currently bound by `POST /api/batch`, and the handler does not care which.
@[http_route text get "/example-query"]
def exampleQuery (db : AppFrame.Db .postgres) : IO String := do
  let rows ← db.query
    "SELECT $1 AS greeting, current_schema()::text AS schema"
    #[.text "Hello from HTTP + AppFrame.Db!"]
  return Lean.toJson rows |>.compress

-- Dependency injection and request parameter
@[http_route get "/db-info"]
def dbInfo (req : HTTP.Request) (db : AppFrame.Db .postgres) : IO DbInfo := do
  let rows ← db.query "SELECT current_schema()::text AS schema"
  let schema :=
    match rows[0]? with
    | some row => (Sql.SqlRow.get .postgres row "schema" : Except String String) |>.toOption |>.getD "unknown"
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
    | none => FFI.PgtestServer.start
  SQLx.withPool url (target := .postgres) fun pool => do
    let state : AppState := { db := pool }
    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println s!"  GET http://{addr}/health"
    IO.println s!"  GET http://{addr}/example-query"
    IO.println s!"  GET http://{addr}/db-info"
    let router := Api.Router.empty
      |>.addRoute health.route
      |>.addRoute exampleQuery.route
      |>.addRoute dbInfo.route
    let server := HTTP.Server.withState state
      |>.addEndpoints router.toHttpEndpoints
    server.serve addr
