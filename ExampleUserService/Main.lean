module

import Lean.Data.Json
import AppFrame.Common.Validation
import AppFrame.Runner
import AppFrame.Runner.PgtestServer
import AppFrame.UserService
import AppFrame.UserService.Permissions

private structure AppState where
  db : SQLx.Pool
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.TenantChecker
  deriving State.FromState, SQLx.WithTxNestable

private structure FooInput where
  tenantId : UserService.TenantId
  message : String
  deriving Lean.FromJson, UserService.Permissions.HasTenants

private instance : Common.Validation.Validatable FooInput where
  validate x :=
    FooInput.mk x.tenantId
      <$> Common.Validation.field "message" (Common.Validation.trimmedNonEmpty x.message)

private structure MeResponse where
  userId : String
  userName : Option String
  detail : String
  deriving Lean.ToJson

private structure FooResponse where
  foo : String
  deriving Lean.ToJson

-- 1. Unprotected endpoint: no permission parameter, no auth check.
@[http_route text get "/health"]
private def health : String :=
  "ok"

-- 2. Authenticated-only endpoint: requires a valid Principal (401 if unauthenticated).
@[http_route get "/me"]
private def me (principal : UserService.Permissions.Principal) : MeResponse :=
  { userId := toString principal.userId
    userName := principal.userName
    detail := s!"global permissions: {principal.permissions.toList}" }

-- 3. Global permission endpoint: requires `foo:bar` on the Principal itself (401 or 403).
@[http_route get "/foo-global", global_permission foo:bar]
private def fooGlobal  : FooResponse  :=
  { foo := "You have global foo:bar permission." }

-- 4. Tenant-scoped permission endpoint: satisfied by global `foo:bar` OR membership `foo:bar` for `input.tenantId`.
@[http_route post "/foo-tenant", tenant_permission foo:bar]
private def fooTenant (input : FooInput) : FooResponse :=
  { foo := s!"You have foo:bar permission in tenant {input.tenantId}. Message: {input.message}" }

-- 5. Plain handler wrapped at registration time with `UserService.Permissions.requirePermRoute "foo:bar"`.
@[http_route text get "/foo-wrapped"]
private def fooWrapped : String :=
  "authorized via requirePermRoute foo:bar"

-- 6. Non-attribute handlers wired via `HTTPServer.RouteExt.json` + permission combinators.
private def fooGlobalPlain : FooResponse :=
  { foo := "You have global foo:bar permission (RouteExt without attributes)." }

private def fooTenantPlain (input : FooInput) : FooResponse :=
  { foo := s!"You have foo:bar permission in tenant {input.tenantId} (RouteExt without attributes). Message: {input.message}" }

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => PgtestServer.start
  SQLx.withPool url fun pool => do
    let schemaJson ← pool.query "SELECT current_schema()::text AS schema"
    let schema :=
      match Lean.Json.parse schemaJson with
      | .ok (.arr rows) =>
        match rows[0]? with
        | some row => (row.getObjValAs? String "schema").toOption.getD "public"
        | none => "public"
      | _ => "public"
    for stmt in Postgres.Ddl.emitSchemaStatements (UserService.postgresSchema.map ({ · with schemaName := schema })) do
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
    let _ ← pool.execute
      "INSERT INTO \"memberships\" (\"userId\", \"tenantId\", \"permissions\")
       VALUES ($1, $2, $3)
       ON CONFLICT (\"userId\", \"tenantId\") DO UPDATE SET \"permissions\" = EXCLUDED.\"permissions\""
      #[.uuid bobId.value.value, .uuid tenant1.value.value, .jsonb (Lean.toJson #[fooBar])]

    let alice : UserService.Permissions.Principal := {
      userId := aliceId
      userName := some "alice"
      permissions := #[fooBar]
    }
    let bob : UserService.Permissions.Principal := {
      userId := bobId
      userName := some "bob"
      permissions := #[]
    }
    let lookupUser : String → IO (Option UserService.Permissions.Principal)
      | "alice" => pure (some alice)
      | "bob" => pure (some bob)
      | _ => pure none

    let state : AppState := {
      db := pool
      auth := UserService.Permissions.devHeaderAuthenticator lookupUser
      checker := UserService.Permissions.membershipTenantChecker pool
    }

    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println s!"  curl http://{addr}/health"
    IO.println s!"  curl -H 'X-User: bob' http://{addr}/me"
    IO.println s!"  curl -H 'X-User: alice' http://{addr}/foo-global"
    IO.println s!"  curl -H 'X-User: alice' http://{addr}/foo-wrapped"
    IO.println s!"  curl -X POST -H 'X-User: bob' -H 'Content-Type: application/json' -d '\{\"tenantId\":\"{tenant1}\",\"message\":\"hello\"}' http://{addr}/foo-tenant"
    IO.println s!"  curl -X POST -H 'X-User: bob' -H 'Content-Type: application/json' -d '\{\"tenantId\":\"{tenant2}\",\"message\":\"denied\"}' http://{addr}/foo-tenant"
    IO.println s!"  curl -H 'X-User: alice' http://{addr}/foo-global-plain"
    IO.println s!"  curl -X POST -H 'X-User: bob' -H 'Content-Type: application/json' -d '\{\"tenantId\":\"{tenant1}\",\"message\":\"hello\"}' http://{addr}/foo-tenant-plain"

    let fooGlobalPlainRoute :=
      HTTPServer.RouteExt.json "GET" "/foo-global-plain" fooGlobalPlain
        |> UserService.Permissions.withGlobalPermission fooBar

    let fooTenantPlainRoute :=
      HTTPServer.RouteExt.json "POST" "/foo-tenant-plain" fooTenantPlain
        |> UserService.Permissions.withTenantPermission fooBar

    let server := HTTPServer.Server.withState state
      |>.addRoute health.route
      |>.addRoute me.route
      |>.addRoute fooGlobal.route
      |>.addRoute fooTenant.route
      |>.addRoute (UserService.Permissions.requirePermRoute fooBar fooWrapped.route)
      |>.addRouteExt fooGlobalPlainRoute
      |>.addRouteExt fooTenantPlainRoute
    server.serve addr
