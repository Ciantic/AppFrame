# State, SQLx, and Native FFI

`AppFrame.State`, `AppFrame.SQLx`, `AppFrame.HTTP`, and `AppFrame.FFI` connect Lean business logic to Rust-backed HTTP, PostgreSQL, and regex runtimes while keeping Lean handlers decoupled from concrete server state types.

## Native FFI Architecture (`appframe_ffi`)

Rather than building and linking multiple separate Rust static libraries, `lakefile.lean` builds a single consolidated `staticlib` crate (`appframe_ffi` in `ffi/appframe_ffi`) that re-exports all `extern "C"` symbols. All Lean `@[extern]` declarations and raw transport types live in `AppFrame.FFI` (`AppFrame.FFI.HTTP`, `AppFrame.FFI.SQLx`, `AppFrame.FFI.RegEx`, `AppFrame.FFI.PgtestServer`), with higher-level Lean APIs layered on top:

- `lean_ffi` — C/Rust FFI helpers (`LeanExternalClass`, `LeanShared` / `lean_mark_mt` for multi-threaded Tokio callbacks)
- `axum_ffi` — Axum HTTP runtime (`AppFrame.FFI.HTTP`), wrapped by `AppFrame.HTTP` (see [http-server.md](http-server.md))
- `sqlx_ffi` — `sqlx::PgPool` and transaction actor (`AppFrame.FFI.SQLx`), wrapped by `AppFrame.SQLx`
- `regex_ffi` — ECMA-262 regular expression matching exposed as `AppFrame.FFI.RegEx`
- `pgtest_server_ffi` — Podman-backed PostgreSQL 18 test server exposed as `AppFrame.FFI.PgtestServer`

`SQLx.Pool` is an `Arc`-backed `LeanExternalClass` (`sqlx::PgPool`), and `HTTP.Server.serve` marks route closures multi-threaded via `LeanShared`, so extracting `SQLx.Pool` from application state shares the pool across Tokio worker threads with no explicit clone FFI call.

## State and Dependency Injection (`AppFrame.State`)

`AppFrame.State` ([AppFrame/State.lean](../AppFrame/State.lean)) separates how an application stores resources (`AppState`) from what each handler asks for:

- **`FromState S α`** ([State/Core.lean](../AppFrame/State/Core.lean)) extracts a dependency `α` from `S` purely (`fromState : S → α`).
- **`WithState S α`** acquires a scoped dependency `α` around a continuation (`withState : S → (α → IO β) → IO β`), with a `low`-priority fallback from `[FromState S α]`.
- **`WithTxState S`** runs an action inside a transaction or savepoint with an updated `S` (`withTxIf : S → (S → IO (Bool × α)) → IO α`), used by [transactional batching](transactional-batching.md).

`deriving State.FromState` ([State/Deriving.lean](../AppFrame/State/Deriving.lean)) generates `FromState` instances for every non-dependent field whose type is **unique** in the structure. If a type appears more than once (for example, primary and read-replica pools), both fields are skipped so overlapping typeclass instances are never generated—wrap distinct roles in distinct structures instead.

`deriving State.WithTxState` ([SQLx/State.lean](../AppFrame/SQLx/State.lean)) is an opt-in deriver for structures with a unique `SQLx.TxNestable` field, teaching `BatchExecutor` how to swap an active transaction into `AppState`. If you do not use `Server.withBatching`, `deriving State.FromState` alone is enough.

```lean
private structure AppState where
  db : SQLx.Pool
  tx : SQLx.TxNestable
  deriving State.FromState, State.WithTxState
```

## PostgreSQL Pools and Nestable Transactions (`AppFrame.SQLx`)

[AppFrame/SQLx/Core.lean](../AppFrame/SQLx/Core.lean) provides `SQLx.connect` and `SQLx.withPool` (which guarantees `pool.close` in a `finally` block), parameterized `query` / `execute` taking `Array AppFrame.Postgres.SqlValue`, and typed `Array AppFrame.Postgres.SqlRow` results.

Parameters and result rows cross the Rust FFI boundary directly as Lean constructor objects via `lean_ffi` (with only `JSON`/`JSONB` values serialized as JSON strings). Values are encoded using `AppFrame.Postgres.ToSqlValue` (which coerces directly to `SqlValue` in parameter arrays like `#[userId, tenantId]`) and decoded from rows using `AppFrame.Postgres.FromSqlValue` (`row.get` / `row.getAt`); `deriving AppFrame.Postgres.Column` (or `AppFrame.DbColumn`) generates both instances automatically.

Rather than exposing raw `commit` and `rollback` methods that callers could forget on an error path, `SQLx.TxNestable` hides transaction lifecycle behind `tx.withTx`:

- When initialized with `SQLx.TxNestable.fromPool pool`, queries run directly on the pool without starting a transaction until `withTx` is called.
- The outermost `withTx` opens a PostgreSQL transaction, commits on normal return, and rolls back automatically on error.
- Any nested `withTx` inside that scope uses `SAVEPOINT` / `RELEASE SAVEPOINT` / `ROLLBACK TO SAVEPOINT`, so handlers that call `tx.withTx` compose cleanly both standalone and inside `POST /api/batch` transactions.

## Isolated Test Databases (`AppFrame.FFI.PgtestServer`)

`AppFrame.FFI.PgtestServer.start` ([AppFrame/FFI/PgtestServer.lean](../AppFrame/FFI/PgtestServer.lean)) starts or attaches to a shared `postgres:18` Podman container, creates a fresh `test_<pid>_<ts>_<n>` schema, and returns a connection URL with `search_path` pinned to that schema. Multiple tests and pools can run concurrently in the same process or across processes without interfering with each other's tables.

## Runnable Examples

- `lake exe example-sqlx-minimal` ([ExampleSQLxMinimal/Main.lean](../ExampleSQLxMinimal/Main.lean)) — connects via `PgtestServer.start` (or `DATABASE_URL`) and runs a parameterized `Pool.query`.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — combines `HTTP`, `AppState`, `SQLx.Pool`, and `SQLx.TxNestable`.
- See [http-server.md](http-server.md) for route definitions and [transactional-batching.md](transactional-batching.md) for `POST /api/batch`.
