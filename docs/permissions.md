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
  db : SQLx.Db
  auth : UserService.Permissions.RequestAuthenticator
  checker : UserService.Permissions.PermissionChecker
  deriving State.Stateful

private structure FooInput where
  tenantId : UserService.TenantId
  message : String
  deriving Lean.FromJson, UserService.Permissions.OwnerTenantIds

@[http_route get "/foo-global", global_permission foo:bar]
private def fooGlobal : FooResponse := ...

@[http_route post "/foo-tenant", tenant_permission foo:bar]
private def fooTenant (input : FooInput) : FooResponse := ...

let authed := Api.Router.empty
  |>.addRoute fooGlobal.route
  |>.addRoute fooTenant.route

let router := Api.Router.empty
  |>.addRoute health.route
  |>.scope UserService.Permissions.authenticate authed

let server := HTTP.Server.withState state
  |>.addEndpoints router.toHttpEndpoints
```

Both `RequestAuthenticator` and `PermissionChecker` are bridged automatically from `State.FromState`, so storing them as fields on `AppState` with `deriving State.Stateful` (or `State.FromState`) satisfies `Authenticator S` and `ScopedPermissionChecker S` (and delegates automatically through `State.WithCtx`). For development and tests, `devHeaderAuthenticator` reads a header (default `"x-user"`), and `membershipPermissionChecker db` queries `memberships.permissions` in PostgreSQL.

## `Principal`, `Subject`, and Pre-resolved Tenant Permissions

`Principal` carries:

- `subject : Subject` — either `.user (id : UserId) (userName : Option String := none)` or `.apiKey (id : ApiKeyId) (name : Option String := none)` (with helpers `userId?`, `apiKeyId?`, `subjectId`, and `displayName?`).
- `permissions : Array Permission` — global permissions checked directly by `@[global_permission]` and as a fast-path for `@[tenant_permission]`.
- `tenantPermissions : Array (TenantId × Array Permission)` — optional pre-resolved tenant-scoped permissions attached at authentication time (for example, by a tenant-scoped API key authenticator).

`checkScopedPermission`, `checkTenantPermission`, and `checkTenantPermissions` satisfy checks from global `permissions` (and pre-resolved `tenantPermissions` for `.tenant`) before consulting `ScopedPermissionChecker`. `membershipPermissionChecker` checks `memberships` for `.user` subjects on `.tenant` / `.tenantUser`, matches `principal.userId?` on `.user`, and returns `false` (fail-closed) for `.apiKey` subjects unless satisfied by global or pre-resolved `tenantPermissions`.

For custom policies on models with composite `@[db_write_guard (tenantId, userId)]`, supply a `PermissionChecker` directly to distinguish `.tenant` (tenant-wide) from `.tenantUser` (member-on-own-row) permissions.

## `Permission`, `OwnerTenantIds`, Extractors, and Middlewares

- **`UserService.Permission`** ([Permission.lean](../AppFrame/UserService/Primitives/Permission.lean)) is an `AppFrame.DbColumn` transparent wrapper around a lowercase `scope:action` string with no whitespace (`Permission.of`, `Permission.parse`).
- **`OwnerTenantIds α`** extracts a deduplicated `OwnerTenantSet` of owner tenants from a payload. Built-in instances handle `TenantId`, `Array α`, `List α`, and `Option α`, and `deriving OwnerTenantIds` generates an instance from a structure's `tenantId` or `ownerTenantId` field.
- **Parameter extractors** (`Principal`, `OptionalPrincipal`, `Require`, `RequireAll`, `TenantAuthorized`, `TenantAuthorizedAll`) read `Principal` (or `OptionalPrincipal`) from state without re-authenticating—letting handlers receive the authenticated `Principal` or enforce permissions via parameter types when attributes aren't used.
- **Middleware combinators** (`authenticate`, `authenticateOptional`, `requirePerm`, `requirePerms`) compose left-to-right via `Middleware.andThen` and attach to routes or groups via `route.withMiddleware` or `router.scope`.

## Practical Caveats

- If `OwnerTenantIds` extracts an empty `OwnerTenantSet` and the caller does not hold the permission globally, `@[tenant_permission]` returns `403 Forbidden`.
- Permissions are checked against committed data, not the in-flight `/api/batch` transaction. `membershipPermissionChecker` ([Membership.lean](../AppFrame/UserService/Permissions/Membership.lean)) is built once at startup with the pool-backed `SQLx.Db`, so a membership granted or revoked earlier in a transaction block does not affect `@[tenant_permission]` checks later in the same block. This is deliberate: what a batch may do is decided by what was true before it ran. Flows such as "create a tenant, then create resources in it" belong in a dedicated endpoint, or in separate root (non-transaction) batch entries, which commit one after another.

## Generated SDK Documentation

Permission metadata lives on `RouteMeta`, so the TypeScript SDK emitter sees it automatically: each generated operation gets a JSDoc block (`Requires authentication`, `Global permissions: ...`, `Scoped permissions: ...`) plus optional `requireAuth` / `permissions` / `scopedPermissions` descriptor fields. This is documentation and UI gating only—enforcement stays on the server. See [Schemas & Zod / TypeScript SDK](zod.md#permissions-in-generated-operations).

## Custom Repository Authorization

`AppFrame.Repository` ([Authorization.lean](../AppFrame/Repository/Authorization.lean)) does not depend on `AppFrame.UserService`. Instead, `queryRoute`, `insertRoute`, `patchRoute`, `mergeRoute`, and `deleteRoute` dispatch authorization through state-driven typeclasses on `(S, M)`:

- `QueryAuthorizer S M` — receives `QueryAuthContext M` (`query`, `graph`, `limits`) after `?q=` decoding and returns `IO (Except Api.Response (Query M))`, allowing policies to validate explicit filters (with `Query.filterValues`) or append scoping filters (`ctx.query |>.filter ...`) before SQL execution.
- `InsertAuthorizer S M`, `PatchAuthorizer S M`, `MergeAuthorizer S M`, `DeleteAuthorizer S M` — receive the validated batch `Array M.Insert` / `Array M.Patch` / `Array M.Merge` / `Array M.Delete` and return `IO (Except Api.Response Unit)`.

When `AppFrame.UserService.Permissions` ([Repository.lean](../AppFrame/UserService/Permissions/Repository.lean)) is imported, it provides `(priority := low)` instances for any state `S` carrying `Principal` (plus `ScopedPermissionChecker S` for write-guarded models). To customize authorization:

1. **Swap in a custom authenticator and policy**: mount your own `Api.Middleware AppState (State.WithCtx MySession AppState)` on the router and define `*Authorizer S M` instances requiring `[FromState S MySession]` (no `UserService` import needed).
2. **Override a single model in a `UserService` app**: keep `UserService.Permissions.authenticate` and define a normal-priority `instance : QueryAuthorizer S MyModel` (or `InsertAuthorizer`, etc.); Lean picks it over `UserService`'s `(priority := low)` default.
3. **One-off route overrides**: start from `publicQueryRoute` / `publicInsertRoute` / `publicPatchRoute` / `publicMergeRoute` / `publicDeleteRoute` and wrap with `AppFrame.Repository.authorizeQuery` or `AppFrame.Repository.authorizeRows` (or `UserService.Permissions.global*Route` / `tenant*Route`).

## Runnable Examples

[ExampleUserService/Main.lean](../ExampleUserService/Main.lean) demonstrates unprotected routes, `Router.scope UserService.Permissions.authenticate`, `Principal` injection, `@[global_permission]`, `@[tenant_permission]`, and `requirePerm` middleware backed by PostgreSQL memberships:

```bash
lake exe example-user-service
```

[ExampleCustomRepositoryPermissions/Main.lean](../ExampleCustomRepositoryPermissions/Main.lean) demonstrates custom, `UserService`-free repository authorization (`QueryAuthorizer`, `InsertAuthorizer`, `PatchAuthorizer`, `DeleteAuthorizer`, `Query.filterValues`, and `publicInsertRoute`) with a custom header authenticator and estate/building membership tables:

```bash
lake exe example-custom-repository-permissions
```
