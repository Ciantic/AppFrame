module

import AppFrame.FFI.PgtestServer
import AppFrame.Postgres
import AppFrame.SQLx
import ExampleCustomRepositoryPermissions.Models
import ExampleCustomRepositoryPermissions.Router

open AppFrame

namespace ExampleCustomRepositoryPermissions

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => FFI.PgtestServer.start
  SQLx.withPool url (target := .postgres) fun pool => do
    let schemaRows ← pool.query "SELECT current_schema()::text AS schema"
    let schema :=
      match schemaRows[0]? with
      | some row => (Sql.SqlRow.get .postgres row "schema" : Except String String) |>.toOption |>.getD "public"
      | none => "public"
    let stmts ← match tables.map ({ · with schemaName := some schema })
        |> Postgres.Ddl.emitSchemaStatements with
      | .ok stmts => pure stmts
      | .error err => throw <| IO.userError s!"DDL error: {err}"
    for stmt in stmts do
      let _ ← pool.execute stmt

    let aliceId : UserId := ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩
    let bobId : UserId := ⟨⟨"01950000-0000-7000-8000-000000000020"⟩⟩
    let estateNorth : EstateId := ⟨⟨"01950000-0000-7000-8000-000000000101"⟩⟩
    let estateSouth : EstateId := ⟨⟨"01950000-0000-7000-8000-000000000102"⟩⟩
    let estateEast : EstateId := ⟨⟨"01950000-0000-7000-8000-000000000103"⟩⟩
    let bldgN1 : BuildingId := ⟨⟨"01950000-0000-7000-8000-000000000201"⟩⟩
    let bldgS1 : BuildingId := ⟨⟨"01950000-0000-7000-8000-000000000202"⟩⟩
    let bldgS2 : BuildingId := ⟨⟨"01950000-0000-7000-8000-000000000203"⟩⟩

    let _ ← pool.execute
      "INSERT INTO \"estates\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid estateNorth.value.value, .text "North", .uuid estateSouth.value.value, .text "South"]
    let _ ← pool.execute
      "INSERT INTO \"buildings\" (\"id\", \"estateId\", \"name\") VALUES ($1, $2, $3), ($4, $5, $6), ($7, $8, $9)
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid bldgN1.value.value, .uuid estateNorth.value.value, .text "N1", .uuid bldgS1.value.value, .uuid estateSouth.value.value, .text "S1", .uuid bldgS2.value.value, .uuid estateSouth.value.value, .text "S2"]
    let _ ← pool.execute
      "INSERT INTO \"estate_members\" (\"estateId\", \"userId\") VALUES ($1, $2)
       ON CONFLICT (\"estateId\", \"userId\") DO NOTHING"
      #[.uuid estateNorth.value.value, .uuid aliceId.value.value]
    let _ ← pool.execute
      "INSERT INTO \"building_members\" (\"buildingId\", \"userId\") VALUES ($1, $2)
       ON CONFLICT (\"buildingId\", \"userId\") DO NOTHING"
      #[.uuid bldgS1.value.value, .uuid aliceId.value.value]

    let state : AppState := { db := pool }
    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println s!"  curl http://{addr}/health"
    IO.println s!"  curl http://{addr}/api/buildings                                                     # 401"
    IO.println s!"  curl -H 'x-user-id: {aliceId.value.value}' http://{addr}/api/buildings              # 200 [N1, S1]"
    IO.println s!"  curl -H 'x-user-id: {bobId.value.value}' http://{addr}/api/buildings                # 200 []"
    IO.println s!"  curl -H 'x-user-id: {aliceId.value.value}' 'http://{addr}/api/buildings?q=%7B%22filters%22%3A%7B%22estateId%22%3A%22{estateSouth.value.value}%22%7D%7D'  # 403"
    IO.println s!"  curl -X POST -H 'x-user-id: {bobId.value.value}' -H 'Content-Type: application/json' -d '[\{\"id\":\"{estateEast.value.value}\",\"name\":\"East\"}]' http://{addr}/api/estates  # 201"
    IO.println s!"  curl -X PATCH -H 'x-user-id: {aliceId.value.value}' -H 'Content-Type: application/json' -d '[\{\"id\":\"{bldgS1.value.value}\",\"name\":\"S1-updated\"}]' http://{addr}/api/buildings  # 200"
    IO.println s!"  curl -X PATCH -H 'x-user-id: {aliceId.value.value}' -H 'Content-Type: application/json' -d '[\{\"id\":\"{bldgS1.value.value}\",\"estateId\":\"{estateNorth.value.value}\"}]' http://{addr}/api/buildings  # 403"

    let router ← match buildRouter with
      | .ok r => pure r
      | .error err => throw <| IO.userError s!"Router error: {err}"
    let server := HTTP.Server.withState state
      |>.addEndpoints router.toHttpEndpoints
    server.serve addr

end ExampleCustomRepositoryPermissions

public def main : IO Unit :=
  ExampleCustomRepositoryPermissions.main