# Permissions

`AppFrame.UserService.Permissions` provides optional, compile-time-checked authentication and authorization for `AppFrame.Runner.HTTPServer` endpoints using concrete `AppFrame.UserService.UserId` and `AppFrame.UserService.TenantId` types. Endpoints that do not declare a permission attribute or parameter have zero auth overhead and do not require auth state in `AppState`.

Import `AppFrame.UserService.Permissions` in services or executables that need endpoint authorization (pure model modules only need `AppFrame.UserService`).

## Decorating Endpoints

### Attributes (`@[global_permission ...]` and `@[tenant_permission ...]`)

Attach permission attributes directly alongside `@[http_route ...]` (in either order, with bare `entity:action` or quoted `"entity:action"`):

```lean
-- Global permission: requires `foo:bar` on the authenticated Principal
@[http_route get "/foo-global", global_permission foo:bar]
def fooGlobal : FooResponse := ...

-- Tenant-scoped permission: satisfied by global `foo:bar` OR membership `foo:bar`
-- in every owner tenant extracted from `OwnerTenantIds` parameters (runs after JSON parse & validation)
@[http_route post "/foo-tenant", tenant_permission foo:bar]
def fooTenant (input : FooInput) : FooResponse := ...
```

If an endpoint uses `@[global_permission ...]` or `@[tenant_permission ...]` on a `Server S` whose state `S` does not provide `Authenticator S` (or `TenantPermissionChecker S`), route registration fails at compile time.

Under the hood, `@[http_route ...]` builds an explicit `AppFrame.Runner.HTTPServer.RouteExt S I` (`<decl>.routeExt`):
- `@[global_permission ...]` appends `beforeGlobalPerm` to `beforeValidation` (runs before JSON parsing/validation).
- `@[tenant_permission ...]` appends `beforeAuth` to `beforeValidation` (`401` before parsing) and `afterTenantPermWith` to `afterValidation` (`403` after JSON parsing and `Validatable` validation).

### `AppFrame.UserService.Permission`

`AppFrame.UserService.Permission` is a `AppFrame.Common.Primitive` wrapping a `{scope}:{action}` string (with transparent JSON serialization, `AppFrame.Postgres.PgType`, `BEq`, `Repr`, `DecidableEq`, `ToString`, and `AppFrame.Common.Validation.Validatable`):

- `AppFrame.UserService.Permission.of scope action` — constructs a `{scope}:{action}` `Permission`.
- `AppFrame.UserService.Permission.parse s` — validates that `s` is lowercase `{scope}:{action}` with no whitespace into `AppFrame.Common.Validation.Validate AppFrame.UserService.Permission`.

## Principal and Authentication

- `AppFrame.UserService.Permissions.Principal` holds `userId : AppFrame.UserService.UserId`, `userName : Option String`, and `permissions : Array AppFrame.UserService.Permission` (global permissions, valid across all tenants).
  - `principal.hasPermission perm` and `principal.hasAllPermissions perms` use exact `BEq` matching.
- `AppFrame.UserService.Permissions.Authenticator S` is the typeclass for authenticating an `AppFrame.Runner.HTTPServer.Request` from application state `S`.
  - A low-priority instance automatically bridges `AppFrame.Runner.State.FromState S AppFrame.UserService.Permissions.RequestAuthenticator`, so adding a `RequestAuthenticator` field to `AppState` with `deriving AppFrame.Runner.State.FromState` is enough.
- `AppFrame.UserService.Permissions.devHeaderAuthenticator lookup (headerName := "x-user")` builds a `RequestAuthenticator` for development and tests.

## Owner Tenant Extraction (`OwnerTenantIds`) and Checking

- `AppFrame.UserService.Permissions.OwnerTenantSet` is the deduplicated set of owner tenancies of a payload (backed by `Std.HashSet`). Build it with `ofList`, `singleton`, or `empty`, and combine with `union` (or `++`, `∅`); `toList`, `isEmpty`, and `contains` expose it.
- `AppFrame.UserService.Permissions.OwnerTenantIds α` extracts those owner tenancies for a request payload `α` (`ownerTenantIds : α → OwnerTenantSet`). Permissions are checked against them.
  - Built-in instances cover `AppFrame.UserService.TenantId`, `Array α`, `List α`, and `Option α`; extraction is deduplicated.
  - `deriving AppFrame.UserService.Permissions.OwnerTenantIds` on a structure generates an instance from its `tenantId` or `ownerTenantId` field (requiring type `AppFrame.UserService.TenantId` or `Option AppFrame.UserService.TenantId`). The same two field names mark the owner tenancy column in `AppFrame.Postgres.Table`.
- `AppFrame.UserService.Permissions.TenantPermissionChecker S` checks whether a `Principal` holds a permission inside a `AppFrame.UserService.TenantId`.
  - A low-priority instance automatically bridges `AppFrame.Runner.State.FromState S AppFrame.UserService.Permissions.TenantChecker`.
- `AppFrame.UserService.Permissions.membershipTenantChecker pool` implements `TenantChecker` by querying `memberships.permissions` in PostgreSQL via `AppFrame.Runner.SQLx.Pool`.

## Parameter Extractors & Route Combinators

You can also inspect the caller or require permissions via handler parameters or route combinators:

| Mechanism | Behavior |
| --- | --- |
| `AppFrame.UserService.Permissions.Principal` | Injects authenticated caller (`401` if unauthenticated). |
| `AppFrame.UserService.Permissions.OptionalPrincipal` | Always succeeds with `principal? : Option Principal`. |
| `AppFrame.UserService.Permissions.Require { value := "foo:bar" }` | Requires authentication (`401`) and global permission (`403` if missing). |
| `AppFrame.UserService.Permissions.RequireAll [...]` | Requires authentication (`401`) and all listed global permissions (`403` if any missing). |
| `AppFrame.UserService.Permissions.TenantAuthorized { value := "foo:bar" } α` | Authenticates (`401`), parses & validates JSON body `α` (`400`/`422`), then checks tenant permissions (`403`). |
| `AppFrame.UserService.Permissions.TenantAuthorizedAll perms α` | Same as `TenantAuthorized`, checking every permission in `perms`. |
| `requireAuthRoute`, `requirePermRoute`, `requirePermsRoute` | Wrap an existing `AppFrame.Runner.HTTPServer.Route S` at registration time. |

## Status Codes

| Situation | Status | JSON Body |
| --- | --- | --- |
| Unauthenticated | `401` | `{"error": "unauthorized", "message": "..."}` |
| Invalid JSON body | `400` | `{"error": "invalid_json", "message": "..."}` |
| Validation failure | `422` | `{"error": "validation_failed", "details": [...]}` |
| Missing permission / empty tenant scope without global perm | `403` | `{"error": "forbidden", "message": "..."}` |
