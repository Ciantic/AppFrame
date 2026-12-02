# Permissions

`AppFrame.UserService.Permissions` ([AppFrame/UserService/Permissions.lean](../AppFrame/UserService/Permissions.lean)) adds opt-in authentication and authorization to `AppFrame.Runner.HTTPServer` routes. Endpoints without permission attributes or parameters incur zero auth overhead and do not require auth state in `AppState`, while protected routes fail at compile time during `Server.addRoute` if `AppState` lacks `Authenticator S` or `TenantPermissionChecker S`.

Import `AppFrame.UserService.Permissions` in services or executables that wire HTTP endpoints; pure model modules only need `AppFrame.UserService`.

## How Global and Tenant Permissions Fit the Route Lifecycle

Permissions hook into `RouteExt` via `HTTPServer.registerRouteGuard` ([Permissions/Attributes.lean](../AppFrame/UserService/Permissions/Attributes.lean)):

- **`@[global_permission scope:action]`** attaches `beforeGlobalPerm` to `beforeValidation`. It authenticates the caller (`401` `{"error": "unauthorized", ...}` if missing/invalid) and checks `Principal.permissions` (`403` `{"error": "forbidden", ...}` if absent) **before** JSON parsing or validation runs.
- **`@[tenant_permission scope:action]`** splits the check across two stages: `beforeAuth` runs in `beforeValidation` (`401` before parsing), and `afterTenantPermWith` runs in `afterValidation` **after** JSON decoding (`400`) and `Validatable` validation (`422`). Deferring the tenant check until `afterValidation` lets `OwnerTenantIds` inspect validated request data; it succeeds if the caller holds the permission globally or in every extracted owner tenant.

```lean
private structure AppState where
  db : SQLx.Pool
  tx : SQLx.TxNestable
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.TenantChecker
  deriving State.FromState, State.WithTxState

private structure FooInput where
  tenantId : UserService.TenantId
  message : String
  deriving Lean.FromJson, UserService.Permissions.OwnerTenantIds

@[http_route get "/foo-global", global_permission foo:bar]
private def fooGlobal : FooResponse := ...

@[http_route post "/foo-tenant", tenant_permission foo:bar]
private def fooTenant (input : FooInput) : FooResponse := ...
```

Both `RequestAuthenticator` and `TenantChecker` are bridged automatically from `State.FromState`, so storing them as fields on `AppState` with `deriving State.FromState` satisfies `Authenticator S` and `TenantPermissionChecker S`. For development and tests, `devHeaderAuthenticator` reads a header (default `"x-user"`), and `membershipTenantChecker pool` queries `memberships.permissions` in PostgreSQL.

## `Permission`, `OwnerTenantIds`, Extractors, and Combinators

- **`UserService.Permission`** ([Permission.lean](../AppFrame/UserService/Primitives/Permission.lean)) is an `AppFrame.Primitive` wrapping a lowercase `scope:action` string with no whitespace (`Permission.of`, `Permission.parse`).
- **`OwnerTenantIds α`** extracts a deduplicated `OwnerTenantSet` of owner tenants from a payload. Built-in instances handle `TenantId`, `Array α`, `List α`, and `Option α`, and `deriving OwnerTenantIds` generates an instance from a structure's `tenantId` or `ownerTenantId` field (matching the same convention as `AppFrame.Postgres.Table`).
- **Parameter extractors** (`Principal`, `OptionalPrincipal`, `Require`, `RequireAll`, `TenantAuthorized`, `TenantAuthorizedAll`) let handlers receive the authenticated `Principal` or enforce permissions directly via parameter types when attributes aren't used.
- **Route combinators** (`requireAuthRoute`, `requirePermRoute`, `requirePermsRoute`) wrap an already-built `HTTPServer.Route S` at registration time—useful when attaching auth to framework-provided routes such as `/api/batch` from `Server.withBatching`.

## Practical Caveats

- If `OwnerTenantIds` extracts an empty `OwnerTenantSet` and the caller does not hold the permission globally, `@[tenant_permission]` returns `403 Forbidden`.
- `membershipTenantChecker` ([Membership.lean](../AppFrame/UserService/Permissions/Membership.lean)) currently queries `SQLx.Pool` rather than `SQLx.TxNestable`, so uncommitted membership rows inserted earlier inside a `/api/batch` transaction are not visible to `@[tenant_permission]` checks in later steps of that transaction.

## Runnable Example

[ExampleUserService/Main.lean](../ExampleUserService/Main.lean) demonstrates unprotected routes, `Principal` injection, `@[global_permission]`, `@[tenant_permission]`, and `requirePermRoute` backed by PostgreSQL memberships:

```bash
lake exe example-user-service
```
