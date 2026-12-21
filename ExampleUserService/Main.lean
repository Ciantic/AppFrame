module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.State
import AppFrame.HTTP
import AppFrame.Payload
import AppFrame.SQLx
import AppFrame.Postgres
import AppFrame.FFI.PgtestServer
import AppFrame.UserService
import AppFrame.UserService.Permissions

open AppFrame

private structure AppState where
  db : AppFrame.Db .postgres
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.PermissionChecker
  deriving State.Stateful

private structure FooInput where
  tenantId : UserService.TenantId
  message : String
  deriving Payload, UserService.Permissions.OwnerTenantIds

private instance : Validation.Validatable FooInput where
  validate x :=
    FooInput.mk x.tenantId
      <$> Validation.field "message" (Validation.trimmedNonEmpty x.message)

private structure MeResponse where
  userId : String
  userName : Option String
  detail : String
  deriving Payload

private structure FooResponse where
  foo : String
  deriving Payload

-- 1. Unprotected endpoint: no permission parameter, no auth check.
@[http_route text get "/health"]
private def health : String :=
  "ok"

-- 2. Authenticated-only endpoint: requires a valid Principal (401 if unauthenticated).
@[http_route get "/me"]
private def me (principal : UserService.Permissions.Principal) : MeResponse :=
  { userId := principal.subjectId
    userName := principal.displayName?
    detail := s!"global permissions: {principal.permissions.toList}" }

-- 3. Global permission endpoint: requires `foo:bar` on the Principal itself (401 or 403).
@[http_route get "/foo-global", global_permission foo:bar]
private def fooGlobal  : FooResponse  :=
  { foo := "You have global foo:bar permission." }

-- 4. Tenant-scoped permission endpoint: satisfied by global `foo:bar` OR membership `foo:bar` for `input.tenantId`.
@[http_route post "/foo-tenant", tenant_permission foo:bar]
private def fooTenant (input : FooInput) : FooResponse :=
  { foo := s!"You have foo:bar permission in tenant {input.tenantId}. Message: {input.message}" }

-- 5. Plain handler wrapped at registration time with `UserService.Permissions.requirePerm "foo:bar"` middleware.
@[http_route text get "/foo-wrapped"]
private def fooWrapped : String :=
  "authorized via requirePerm foo:bar"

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
    let stmts ← match (UserService.schema .postgres).tables.map ({ · with schemaName := some schema })
        |> Postgres.Ddl.emitSchemaStatements with
      | .ok stmts => pure stmts
      | .error err => throw <| IO.userError s!"DDL error: {err}"
    for stmt in stmts do
      let _ ← pool.execute stmt

    let aliceId : UserService.UserId := { value := { value := "01950000-0000-7000-8000-000000000010" } }
    let bobId : UserService.UserId := { value := { value := "01950000-0000-7000-8000-000000000020" } }
    let tenant1 : UserService.TenantId := { value := { value := "01950000-0000-7000-8000-000000000001" } }
    let tenant2 : UserService.TenantId := { value := { value := "01950000-0000-7000-8000-000000000002" } }

    let _ ← pool.execute
      "INSERT INTO \"tenants\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid tenant1.value.value, .text "Acme Corp", .uuid tenant2.value.value, .text "Beta Corp"]
    let _ ← pool.execute
      "INSERT INTO \"users\" (\"id\", \"userName\") VALUES ($1, $2), ($3, $4)
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid aliceId.value.value, .text "alice", .uuid bobId.value.value, .text "bob"]

    -- Seed bob with tenant-scoped `foo:bar` in tenant1 only.
    let fooBar := UserService.Permission.of "foo" "bar"
    let pArray ← IO.ofExcept <| Sql.SqlColumn.encode (b := .postgres) #[fooBar]
    let _ ← pool.execute
      "INSERT INTO \"memberships\" (\"userId\", \"tenantId\", \"permissions\")
       VALUES ($1, $2, $3)
       ON CONFLICT (\"userId\", \"tenantId\") DO UPDATE SET \"permissions\" = EXCLUDED.\"permissions\""
      #[.uuid bobId.value.value, .uuid tenant1.value.value, pArray]

    let alice : UserService.Permissions.Principal := {
      subject := .user aliceId (some "alice")
      permissions := #[fooBar]
    }
    let bob : UserService.Permissions.Principal := {
      subject := .user bobId (some "bob")
      permissions := #[]
    }
    let lookupUser : String → IO (Option UserService.Permissions.Principal)
      | "alice" => pure (some alice)
      | "bob" => pure (some bob)
      | _ => pure none

    let state : AppState := {
      db := pool
      auth := UserService.Permissions.devHeaderAuthenticator lookupUser
      checker := UserService.Permissions.membershipPermissionChecker pool
    }

    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println s!"  curl http://{addr}/health"
    IO.println s!"  curl -H 'X-User: bob' http://{addr}/me"
    IO.println s!"  curl -H 'X-User: alice' http://{addr}/foo-global"
    IO.println s!"  curl -H 'X-User: alice' http://{addr}/foo-wrapped"
    IO.println s!"  curl -X POST -H 'X-User: bob' -H 'Content-Type: application/json' -d '\{\"tenantId\":\"{tenant1}\",\"message\":\"hello\"}' http://{addr}/foo-tenant"
    IO.println s!"  curl -X POST -H 'X-User: bob' -H 'Content-Type: application/json' -d '\{\"tenantId\":\"{tenant2}\",\"message\":\"denied\"}' http://{addr}/foo-tenant"

    let authed := Api.Router.empty
      |>.addRoute me.route
      |>.addRoute fooGlobal.route
      |>.addRoute fooTenant.route
      |>.addRoute (fooWrapped.route |>.withMiddleware (UserService.Permissions.requirePerm fooBar))

    let router := Api.Router.empty
      |>.addRoute health.route
      |>.scope UserService.Permissions.authenticate authed

    let server := HTTP.Server.withState state
      |>.addEndpoints router.toHttpEndpoints
    server.serve addr
