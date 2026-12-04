# Permissions

`AppFrame.UserService.Permissions` ([AppFrame/UserService/Permissions.lean](../AppFrame/UserService/Permissions.lean)) adds opt-in, compile-time-checked authentication and authorization to `AppFrame.HTTP` routes.

Instead of every middleware, guard, and parameter extractor re-running authentication, `authenticate` runs **once** as a state-enriching middleware (`Middleware S (State.WithCtx Principal S)`). Downstream permission middlewares, attributes, and handlers require `[State.FromState S Principal]`, so forgetting to mount a protected route inside `authenticate` fails at compile time.

Import `AppFrame.UserService.Permissions` in services or executables that wire HTTP endpoints; pure model modules only need `AppFrame.UserService`.

## How Authentication and Permissions Fit Together

- **`authenticate`** (`Middleware S (State.WithCtx Principal S)`) runs `Authenticator.authenticate` once before body parsing (`401` `{"error": "unauthorized", ...}` on failure) and attaches `Principal` to the inner state.
- **`authenticateOptional`** (`Middleware S (State.WithCtx OptionalPrincipal S)`) attaches `OptionalPrincipal` without short-circuiting with `401`.
- **`@[global_permission scope:action]`** attaches `requirePerm` (`Middleware S S`) to `Route`. It reads `Principal` from `State.FromState S Principal` and checks `Principal.permissions` (`403` `{"error": "forbidden", ...}` if absent) **before** JSON parsing or validation runs.
- **`@[tenant_permission scope:action]`** attaches `afterTenantPermWith` in `afterValidation` **after** JSON decoding (`400`) and `Validatable` validation (`422`). It reads `Principal` from `State.FromState S Principal` (no second auth call) and succeeds if the caller holds the permission globally or in every tenant extracted by `OwnerTenantIds`.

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

let authed := HTTP.Router.empty
  |>.addRoute fooGlobal.route
  |>.addRoute fooTenant.route

let router := HTTP.Router.empty
  |>.addRoute health.route
  |>.scope UserService.Permissions.authenticate authed

let server := HTTP.Server.withState state
  |>.addEndpoints router.toEndpoints
```

Both `RequestAuthenticator` and `TenantChecker` are bridged automatically from `State.FromState`, so storing them as fields on `AppState` with `deriving State.FromState` satisfies `Authenticator S` and `TenantPermissionChecker S` (and delegates automatically through `State.WithCtx`). For development and tests, `devHeaderAuthenticator` reads a header (default `"x-user"`), and `membershipTenantChecker pool` queries `memberships.permissions` in PostgreSQL.

## `Permission`, `OwnerTenantIds`, Extractors, and Middlewares

- **`UserService.Permission`** ([Permission.lean](../AppFrame/UserService/Primitives/Permission.lean)) is an `AppFrame.DbColumn` transparent wrapper around a lowercase `scope:action` string with no whitespace (`Permission.of`, `Permission.parse`).
- **`OwnerTenantIds α`** extracts a deduplicated `OwnerTenantSet` of owner tenants from a payload. Built-in instances handle `TenantId`, `Array α`, `List α`, and `Option α`, and `deriving OwnerTenantIds` generates an instance from a structure's `tenantId` or `ownerTenantId` field (matching the same convention as `AppFrame.Postgres.Table`).
- **Parameter extractors** (`Principal`, `OptionalPrincipal`, `Require`, `RequireAll`, `TenantAuthorized`, `TenantAuthorizedAll`) read `Principal` (or `OptionalPrincipal`) from state without re-authenticating—letting handlers receive the authenticated `Principal` or enforce permissions via parameter types when attributes aren't used.
- **Middleware combinators** (`authenticate`, `authenticateOptional`, `requirePerm`, `requirePerms`) compose left-to-right via `Middleware.andThen` and attach to routes or groups via `route.withMiddleware` or `router.scope`.

## Practical Caveats

- If `OwnerTenantIds` extracts an empty `OwnerTenantSet` and the caller does not hold the permission globally, `@[tenant_permission]` returns `403 Forbidden`.
- `membershipTenantChecker` ([Membership.lean](../AppFrame/UserService/Permissions/Membership.lean)) currently queries `SQLx.Pool` rather than `SQLx.TxNestable`, so uncommitted membership rows inserted earlier inside a `/api/batch` transaction are not visible to `@[tenant_permission]` checks in later steps of that transaction.

## Runnable Example

[ExampleUserService/Main.lean](../ExampleUserService/Main.lean) demonstrates unprotected routes, `Router.scope UserService.Permissions.authenticate`, `Principal` injection, `@[global_permission]`, `@[tenant_permission]`, and `requirePerm` middleware backed by PostgreSQL memberships:

```bash
lake exe example-user-service
```
