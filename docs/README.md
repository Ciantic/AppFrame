# AppFrame Documentation

`AppFrame` is a Lean 4 (`leanprover/lean4:v4.36.0`) framework for building database-backed backend applications, with Rust-backed HTTP (`hyper`) and PostgreSQL / SQLite (`sqlx`) runtimes.

## Package Structure

The repository is a single root Lake package ([lakefile.lean](../lakefile.lean)) with core libraries and one removable example service:

- `AppFrame.Sql` — backend-agnostic SQL abstraction: `Target`, `Backend`, `PlanError`, `SqlType`/`SqlTypeKind`, `SqlValue`, `ToSqlValue`/`FromSqlValue`, `SqlRow`, semantic `@[db_default ...]`, `ColumnDef`, `TableSchema`, `deriving AppFrame.Sql.Column`, and `deriving AppFrame.Sql.Table`
- `AppFrame.Postgres` — isolated PostgreSQL backend (codecs, DDL emission, query and write planners)
- `AppFrame.Sqlite` — isolated SQLite backend (`STRICT` DDL, codecs, query and write planners)
- `AppFrame.Planning` — typed validation and compilation through a supplied dialect (`emitSchemaStatements`, `renderSelect`, `planInsert`/`planPatch`/`planMerge`/`planDelete`, `Query.planModels`/`planProjections`/`planInto`)
- `AppFrame` — primitives, `AppFrame.Schema` (target-neutral schema AST & registry), `AppFrame.Payload` / `AppFrame.Transparent` / `AppFrame.DbTable` / `AppFrame.DbColumn` composite derivers, JSON serialization, validation, and relations (zero dependency on Postgres, SQLite, or SQLx)
- `AppFrame.Repository` — repository layer: `AppFrame.Repository.Keys` (`DbKeys` deriving: nominal `M.PK` / `M.PKV` key structures), `AppFrame.Repository.Queryable` (type-safe query builder, `DbQueryable` deriving, `Query ↔ JSON` wire format, `QueryGraph`, and typed projections), `AppFrame.Repository.Insertable` (`DbInsertable` deriving, multi-row inserts, constraint classification, and `insertRoute`), `AppFrame.Repository.Patchable` (`DbPatchable` deriving, single/batch updates, optimistic concurrency, and `patchRoute`), `AppFrame.Repository.Mergeable` (`DbMergeable` deriving, full-record upsert, optimistic concurrency, and `mergeRoute`), and `AppFrame.Repository.Deleteable` (`DbDeleteable` deriving, single/batch hard deletes, optimistic concurrency, and `deleteRoute`)
- `AppFrame.FFI` — thin `@[extern]` native bindings (`HTTP`, `SQLx`, `RegEx`, `PgtestServer`)
- `AppFrame.State` — `FromState`, `SetState`, and `WithCtx` dependency injection abstractions
- `AppFrame.Api` — transport-agnostic routing (`Api.Route`, `Api.Router`, `Api.Request`, `Api.Response`, `Api.Middleware`), `@[api_route]`, `@[api_error]`, and CPS request extraction (`FromRequest`, `FromRequestBody`, `FromRequestQuery`)
- `AppFrame.HTTP` — `hyper`-backed HTTP server, `@[http_route]`, and HTTP ↔ `Api` wire adapter (`toHttpEndpoint?`, `toHttpEndpoints`)
- `AppFrame.SDK` — `ApiSpec` route extraction, Zod v4 (`AppFrame.SDK.Zod`), Draft 2020-12 JSON Schema (`AppFrame.SDK.JsonSchema`), and TypeScript SDK generation (`AppFrame.SDK.TypeScript`)
- `AppFrame.Dialect` — pure schema, query and write compilation contracts
- `AppFrame.Database` — service schemas, typed database handles and route bindings
- `AppFrame.Db` — shared driver interface, transactions, result decoding and write execution
- `AppFrame.SQLx` — PostgreSQL and SQLite connection pools and SQLx driver adapter
- `AppFrame.Batching` — transactional `POST /api/batch` executor bridging `Api`, `Db`, and `State`
- `AppFrame.UserService` — `Tenant`, `User`, `Role`, `Membership`, `UserSession`, `ApiKey`, and opt-in endpoint permissions (`AppFrame.UserService.Permissions`)
- `ExampleBackend.InvoicingService` — an independently removable PostgreSQL example service; core libraries and their tests do not depend on it

Documentation uses canonical declaration names; application code typically opens `AppFrame`.

## Contents

- [Choosing a database for a service](service-databases.md) — typed dependencies, schema placement and shared transactions.
- [Why each dialect builds its own SQL](database-design.md) — how a batch crosses the repository, dialect and driver boundaries.
- [Adding a database dialect](dialects.md) — pure compilers, drivers and a standalone test package.
- [Deriving and JSON](deriving-and-json.md) — `AppFrame.Payload`, `AppFrame.Transparent`, `AppFrame.DbTable` / `AppFrame.DbColumn`, transparent JSON, `tryDerive`, and scalar JSON instances.
- [Validation](validation.md) — `Validate` applicative error accumulation, `ValidateFields` / `Validatable` deriving, and cross-field rules.
- [Schemas & Zod / TypeScript SDK](zod.md) — `AppFrame.Schema` neutral AST & registry, `AppFrame.SDK.Zod`, `ApiSpec`, and TypeScript SDK emission.
- [Using SQLite](sqlite.md) — `AppFrame.Sql`, `AppFrame.Sqlite`, `AppFrame.Planning`, semantic `@[db_default ...]`, `@[db_subquery]`, SQLite storage encodings, and `busy` handling.
- [PostgreSQL Schema & Table Deriving](postgres.md) — `SqlType`, `ToSqlValue`/`FromSqlValue`, `@[db_write_guard]`, `deriving AppFrame.Sql.Table`, guard-scoped FKs, and `AppFrame.Postgres.Ddl`.
- [Relations and Navigation](relations.md) — `Relation`, `WithIncludes`, import-cycle placement, and current limitations.
- [Querying, Wire Format, and Includes](querying.md) — `deriving DbQueryable`, `M.cols`, `Query ↔ JSON` wire format, `QueryGraph`, and batched split-query `include` execution.
- [Inserting, Batch Validation, and HTTP Insert Routes](inserting.md) — `deriving DbKeys` (`M.PK` / `M.PKV`), `deriving DbInsertable`, `M.Insert`, `planInsert`, driver error classification, and `insertRoute`.
- [Patching, Optimistic Concurrency, and HTTP Patch Routes](patching.md) — `deriving DbPatchable`, `M.Patch`, `M.emptyPatch`, `planPatch`, version-conflict diagnosis, and `patchRoute`.
- [Merging (Full-Record Upsert), Optimistic Concurrency, and HTTP Put Routes](merging.md) — `deriving DbMergeable`, `M.Merge`, `M.toMerge`, `MergeOutcome` / `MergeAction`, `planMerge`, and `mergeRoute`.
- [Hard Deleting, Concurrency Checks, and HTTP Delete Routes](deleting.md) — `deriving DbDeleteable`, `M.Delete` (with optional write guards), `M.toDelete`, `planDelete`, and `deleteRoute`.
- [Typed Query Projections](typed-query-projections.md) — `@[projection_of M]`, `@[db_relation]`, `QueryProjection`, and `db.queryInto` for static scalar and nested DTO projections without `Present`.
- [State, SQLx, and Native FFI](state-and-sqlx.md) — `appframe_ffi`, `State` (`FromState`, `SetState`, `WithCtx`), `AppFrame.Db`, and `FFI.PgtestServer`.
- [API Routing and HTTP](http-server.md) — `@[api_route]`, `@[http_route]`, CPS request extraction (`FromRequest`, `FromRequestBody`, `FromRequestQuery`), `Api.Route`/`Api.Router`/`HTTP.Endpoint` lifecycle, and custom parsers.
- [Typed API Error Handling](error-handling.md) — `ApiError`, `@[api_error]`, `deriving ApiError`, `Except` handlers, `RouteMeta.errors` accumulation, and Zod error schema emission.
- [Transactional Batching](transactional-batching.md) — `POST /api/batch`, `operationId` dispatch, `@[not_batchable]` / `@[not_transactional]`, `Db` savepoints, and permissions behavior.
- [Permissions](permissions.md) — `@[global_permission]`, `@[tenant_permission]`, `OwnerTenantIds`, `Principal`, `ScopedPermissionChecker`, `membershipPermissionChecker`, and route combinators.
- [Testing](testing.md) — `AppFrameTests` / `InvoicingServiceTests` layout, `@[test]` registration, `#collectTests`, `--unit` / `--db` / `--list` / filter flags, and how to add new unit and DB tests.

### Future Design Notes

- [Navigations & Includes](future/navigations-and-includes.md) — Join keys on `Relation`, nested `IncludeTree`, and ergonomic accessors.
- [`SchemaExpr` Improvements](future/schema-expr.md) — Field-level metadata, docstring extraction, recursive schemas, and lower-priority enhancements.
- [WebSocket Transport](future/websocket.md) — Reusing `Api.Router` over persistent WebSocket connections with connection-time `Principal` injection.
- [MQTT Transport](future/mqtt.md) — Topic-to-`operationId` dispatch, MQTT v5 request/response, and broker-level auth on `Api.Router`.

## Typical Commands

```bash
# Build all default libraries and example executables
lake build

# Run all core framework tests (unit + SQLite + PostgreSQL)
lake test

# Run only pure / in-process unit tests (no DB startup)
lake test -- --unit

# Run only SQLite integration tests (no Postgres startup)
lake test -- --db --backend sqlite

# Run only PostgreSQL integration tests
lake test -- --db --backend postgres

# List matching tests and descriptions without running them
lake test -- --list

# Run the standalone SQLite-only minimal example
lake exe example-sqlite-minimal

# Run the standalone InvoicingService example tests
lake exe invoicing-service-tests

# Print the combined UserService + InvoicingService PostgreSQL DDL
./schema.sh
```
