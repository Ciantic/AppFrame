# AppFrame Documentation

`AppFrame` is a Lean 4 (`leanprover/lean4:v4.36.0`) framework for building database-backed backend applications, with Rust-backed HTTP (`hyper`) and PostgreSQL (`sqlx`) runtimes.

## Package Structure

The repository is a single root Lake package ([lakefile.lean](../lakefile.lean)) with core libraries and one removable example service:

- `AppFrame` — primitives, `AppFrame.Schema` (target-neutral schema AST & registry), `AppFrame.Payload` / `AppFrame.Transparent` / `AppFrame.DbTable` / `AppFrame.DbColumn` composite derivers, JSON serialization, validation, and relations
- `AppFrame.Repository` — repository layer: `AppFrame.Repository.Keys` (`DbKeys` deriving: nominal `M.PK` / `M.PKV` key structures), `AppFrame.Repository.Queryable` (type-safe query builder, `DbQueryable` deriving, `Query ↔ JSON` wire format, `QueryGraph`, and typed projections), `AppFrame.Repository.Insertable` (`DbInsertable` deriving, multi-row `INSERT ... RETURNING`, constraint classification, and `insertRoute`), `AppFrame.Repository.Patchable` (`DbPatchable` deriving, single/batch `UPDATE ... RETURNING`, optimistic concurrency, and `patchRoute`), `AppFrame.Repository.Mergeable` (`DbMergeable` deriving, single-statement `MERGE ... RETURNING merge_action()`, optimistic concurrency, and `mergeRoute`), and `AppFrame.Repository.Deleteable` (`DbDeleteable` deriving, single/batch hard `DELETE ... RETURNING`, optimistic concurrency, and `deleteRoute`)
- `AppFrame.Postgres` — `PgType`, `SqlValue`, `ToSqlValue`/`FromSqlValue`, `ColumnDef`, `TableSchema`, `deriving AppFrame.Postgres.Column`, `deriving AppFrame.Postgres.Table`, and pure SQL DDL emission
- `AppFrame.FFI` — thin `@[extern]` native bindings (`HTTP`, `SQLx`, `RegEx`, `PgtestServer`)
- `AppFrame.State` — `FromState`, `SetState`, and `WithCtx` dependency injection abstractions
- `AppFrame.Api` — transport-agnostic routing (`Api.Route`, `Api.Router`, `Api.Request`, `Api.Response`, `Api.Middleware`), `@[api_route]`, `@[api_error]`, and CPS request extraction (`FromRequest`, `FromRequestBody`, `FromRequestQuery`)
- `AppFrame.HTTP` — `hyper`-backed HTTP server, `@[http_route]`, and HTTP ↔ `Api` wire adapter (`toHttpEndpoint?`, `toHttpEndpoints`)
- `AppFrame.SDK` — `ApiSpec` route extraction, Zod v4 (`AppFrame.SDK.Zod`), Draft 2020-12 JSON Schema (`AppFrame.SDK.JsonSchema`), and TypeScript SDK generation (`AppFrame.SDK.TypeScript`)
- `AppFrame.SQLx` — `sqlx`-backed PostgreSQL `Db` handle (pool or transaction)
- `AppFrame.Batching` — transactional `POST /api/batch` executor bridging `Api`, `SQLx`, and `State`
- `AppFrame.UserService` — `Tenant`, `User`, `Role`, `Membership`, `UserSession`, and opt-in endpoint permissions (`AppFrame.UserService.Permissions`)
- `ExampleBackend.InvoicingService` — an independently removable example service; core libraries and their tests do not depend on it

Documentation uses canonical declaration names; application code typically opens `AppFrame`.

## Contents

- [Deriving and JSON](deriving-and-json.md) — `AppFrame.Payload`, `AppFrame.Transparent`, `AppFrame.DbTable` / `AppFrame.DbColumn`, transparent JSON, `tryDerive`, and scalar JSON instances.
- [Validation](validation.md) — `Validate` applicative error accumulation, `ValidateFields` / `Validatable` deriving, and cross-field rules.
- [Schemas & Zod / TypeScript SDK](zod.md) — `AppFrame.Schema` neutral AST & registry, `AppFrame.SDK.Zod`, `ApiSpec`, and TypeScript SDK emission.
- [PostgreSQL Schema & Table Deriving](postgres.md) — `PgType`, `ToSqlValue`/`FromSqlValue`, `@[db_write_guard]`, `deriving AppFrame.Postgres.Table`, guard-scoped FKs, and `AppFrame.Postgres.Ddl`.
- [Relations and Navigation](relations.md) — `Relation`, `WithIncludes`, import-cycle placement, and current limitations.
- [Querying, Wire Format, and Includes](querying.md) — `deriving DbQueryable`, `M.cols`, `Query ↔ JSON` wire format, `QueryGraph`, and batched split-query `include` execution.
- [Inserting, Batch Validation, and HTTP Insert Routes](inserting.md) — `deriving DbKeys` (`M.PK` / `M.PKV`), `deriving DbInsertable`, `M.Insert`, `planInsert`, PostgreSQL constraint classification, and `insertRoute`.
- [Patching, Optimistic Concurrency, and HTTP Patch Routes](patching.md) — `deriving DbPatchable`, `M.Patch`, `M.emptyPatch`, `planPatch`, version-conflict diagnosis, and `patchRoute`.
- [Merging (Full-Record Upsert), Optimistic Concurrency, and HTTP Put Routes](merging.md) — `deriving DbMergeable`, `M.Merge`, `M.toMerge`, `MergeOutcome` / `MergeAction`, `planMerge`, and `mergeRoute`.
- [Hard Deleting, Concurrency Checks, and HTTP Delete Routes](deleting.md) — `deriving DbDeleteable`, `M.Delete` (with optional write guards), `M.toDelete`, `planDelete`, and `deleteRoute`.
- [Typed Query Projections](typed-query-projections.md) — `@[projection_of M]`, `@[db_relation]`, `QueryProjection`, and `db.queryInto` for static scalar and nested DTO projections without `Present`.
- [State, SQLx, and Native FFI](state-and-sqlx.md) — `appframe_ffi`, `State` (`FromState`, `SetState`, `WithCtx`), `SQLx.Db`, and `FFI.PgtestServer`.
- [API Routing and HTTP](http-server.md) — `@[api_route]`, `@[http_route]`, CPS request extraction (`FromRequest`, `FromRequestBody`, `FromRequestQuery`), `Api.Route`/`Api.Router`/`HTTP.Endpoint` lifecycle, and custom parsers.
- [Typed API Error Handling](error-handling.md) — `ApiError`, `@[api_error]`, `deriving ApiError`, `Except` handlers, `RouteMeta.errors` accumulation, and Zod error schema emission.
- [Transactional Batching](transactional-batching.md) — `POST /api/batch`, `operationId` dispatch, `@[not_batchable]` / `@[not_transactional]`, `Db` savepoints, and permissions behavior.
- [Permissions](permissions.md) — `@[global_permission]`, `@[tenant_permission]`, `OwnerTenantIds`, `Principal`, `ScopedPermissionChecker`, `membershipPermissionChecker`, and route combinators.
- [Testing](testing.md) — `AppFrameTests` / `InvoicingServiceTests` layout, `@[test]` registration, `#collectTests`, `--unit` / `--db` / `--list` / filter flags, and how to add new unit and DB tests.

### Future Design Notes

- [SQLite alongside PostgreSQL](future/sqlite.md) — Implementation plan for independent SQL builders, column defaults, Lean generators and tests across both databases.
- [Navigations & Includes](future/navigations-and-includes.md) — Join keys on `Relation`, nested `IncludeTree`, and ergonomic accessors.
- [`SchemaExpr` Improvements](future/schema-expr.md) — Field-level metadata, docstring extraction, recursive schemas, and lower-priority enhancements.
- [WebSocket Transport](future/websocket.md) — Reusing `Api.Router` over persistent WebSocket connections with connection-time `Principal` injection.
- [MQTT Transport](future/mqtt.md) — Topic-to-`operationId` dispatch, MQTT v5 request/response, and broker-level auth on `Api.Router`.

## Typical Commands

```bash
# Build all default libraries and example executables
lake build

# Run all core framework tests (unit + PostgreSQL integration)
lake test

# Run only pure / in-process unit tests (no Postgres startup)
lake test -- --unit

# List matching tests and descriptions without running them
lake test -- --unit --list

# Run the standalone InvoicingService example tests
lake exe invoicing-service-tests

# Print the combined UserService + InvoicingService PostgreSQL DDL
./schema.sh
```
