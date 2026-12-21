# State, SQLx, and Native FFI

`AppFrame.State`, `AppFrame.SQLx`, `AppFrame.HTTP`, and `AppFrame.FFI` connect Lean business logic to Rust-backed HTTP, PostgreSQL, and regex runtimes while keeping Lean handlers decoupled from concrete server state types.

## Native FFI Architecture (`appframe_ffi`)

`lakefile.lean` builds a single Rust static library with HTTP and regex bindings. Downstream packages can disable SQLx as shown in [Adding a database dialect](dialects.md). The PostgreSQL test server is included in the root build. All Lean `@[extern]` declarations and raw transport types live in `AppFrame.FFI` (`AppFrame.FFI.HTTP`, `AppFrame.FFI.SQLx`, `AppFrame.FFI.RegEx`, `AppFrame.FFI.PgtestServer`), with higher-level Lean APIs layered on top:

- `lean_ffi` — C/Rust FFI helpers (`LeanExternalClass`, `LeanShared` / `lean_mark_mt` for multi-threaded Tokio callbacks)
- `hyper_ffi` — `hyper` HTTP runtime (`AppFrame.FFI.HTTP`), wrapped by `AppFrame.HTTP` (see [http-server.md](http-server.md))
- `sqlx_ffi` — `sqlx::PgPool` and transaction actor (`AppFrame.FFI.SQLx`), wrapped by `AppFrame.SQLx`
- `regex_ffi` — ECMA-262 regular expression matching exposed as `AppFrame.FFI.RegEx`
- `pgtest_server_ffi` — Podman-backed PostgreSQL 18 test server exposed as `AppFrame.FFI.PgtestServer`

The SQLx driver wraps its pool in an `Arc`-backed `LeanExternalClass`, and `HTTP.Server.serve` marks route closures multi-threaded via `LeanShared`, so extracting `AppFrame.Db` from application state shares the pool across Tokio worker threads with no explicit clone FFI call.

## State and Dependency Injection (`AppFrame.State`)

`AppFrame.State` ([AppFrame/State.lean](../AppFrame/State.lean)) separates how an application stores resources (`AppState`) from what each handler asks for:

- **`FromState S α`** ([State/Core.lean](../AppFrame/State/Core.lean)) extracts a dependency `α` from `S` purely (`fromState : S → α`).
- **`SetState S α`** replaces a dependency `α` inside `S` purely (`setState : S → α → S`), used by [transactional batching](transactional-batching.md) to swap an active transactional `AppFrame.Db` into `AppState` (including through `WithCtx`).
- **`WithCtx E S`** layers a per-request (or per-invocation) context value `E` on top of `S`, serving `FromState` and `SetState` for `E` at high priority while delegating all other dependencies to `S`.

`deriving State.Stateful` ([State/Deriving.lean](../AppFrame/State/Deriving.lean)) generates both `FromState` and `SetState` instances for every non-dependent field whose type is **unique** in the structure (you can also derive `State.FromState` or `State.SetState` individually when you only want one direction). If a type appears more than once (for example, primary and read-replica pools), both fields are skipped so overlapping typeclass instances are never generated—wrap distinct roles in distinct structures instead.

```lean
private structure AppState where
  db : AppFrame.Db
  deriving State.Stateful
```

### Scoped Resources, Per-Request State, and Future Entrypoints

`AppFrame.State` stays intentionally pure (`S → α` and `S → α → S`) because effectful acquisition, cleanup, and failure handling belong to the boundary that knows the execution lifecycle:

- **Shared per-request resources (push via `Middleware` + `WithCtx`)**: when a value needs to be created once per request and shared across middlewares, guards, and the handler—such as an authenticated `Principal`, a tracing span, or a per-request cache backed by `IO.Ref`—create it in a middleware (`Middleware.provideIO`, `Middleware.provideExcept`, or `Middleware.ofFn` with `try`/`finally` for cleanup) and attach it via `WithCtx`:

  ```lean
  structure RequestCache where
    ref : IO.Ref (Std.HashMap String String)

  def withRequestCache {S : Type} :
      AppFrame.Api.Middleware S (AppFrame.State.WithCtx RequestCache S) :=
    AppFrame.Api.Middleware.provideIO fun _ _ => do
      return { ref := ← IO.mkRef {} }
  ```

  Every downstream middleware, guard, and handler receives the same instance via `[FromState S RequestCache]`.
- **Pull-based request-scoped extraction (`FromRequest`)**: when a resource is only needed by individual handlers that ask for it as a parameter—and needs `try`/`finally` bracketing, access to `Api.Request`, or typed API error responses—implement `AppFrame.Api.FromRequest S α` directly (its CPS signature `S → Api.Request → (α → IO Api.Response) → IO Api.Response` keeps the resource alive for the duration of the handler and can declare `errors : Array RouteErrorSpec`).
- **Adding future non-HTTP DI entrypoints**: if you add another DI-driven runner (such as a background job worker, queue consumer, or CLI dispatcher), give it its own entrypoint-specific CPS extractor typeclass tailored to its context and result/error type (for example `FromJob S α` with `S → JobContext → (α → IO JobResult) → IO JobResult`) and bridge `FromState` at `low` priority in two lines:

  ```lean
  public instance (priority := low) {S α : Type} [AppFrame.State.FromState S α] : FromJob S α where
    withExtracted s _ k := AppFrame.State.FromState.fromState s |> k
  ```

  Every `AppState` field and `WithCtx` layer then works across HTTP and the new entrypoint automatically, while each entrypoint keeps full control over its own context, cleanup, and error model.

## SQLx Pools and Transactions (`AppFrame.SQLx`)

[AppFrame/SQLx/Core.lean](../AppFrame/SQLx/Core.lean) provides `SQLx.withPool` (which opens a PostgreSQL or SQLite connection pool for a given `target : Sql.Dialect` and closes it in a `finally` block). [AppFrame.Db](../AppFrame/Db.lean) provides parameterized `query` / `queryTyped` / `execute` taking `Array AppFrame.Sql.SqlValue`, and typed `Array AppFrame.Sql.SqlRow` results.

Parameters and result rows cross the Rust FFI boundary directly as Lean constructor objects via `lean_ffi` (with only `JSON`/`JSONB` values serialized as JSON strings). Values are encoded for a specific backend with `AppFrame.Sql.SqlColumn.encode (b := ...)` (or explicit `SqlValue` constructors) and decoded from rows with `AppFrame.Sql.SqlRow.get` / `AppFrame.Sql.SqlRow.getAt`; `deriving AppFrame.Sql.Column` (or `AppFrame.DbColumn`) generates `low`-priority `ColumnMeta` and `SqlColumn b` instances automatically.

`AppFrame.Db` is one type for both roles: a pool-backed handle and an active transaction (or `SAVEPOINT`) on one of its connections. `query` and `execute` behave identically in both cases, so a handler that receives a `Db` does not need to know whether it was reached through `POST /api/batch`.

The representation is private, so both pool and transaction lifecycles are always scoped:

- `SQLx.withPool` opens a PostgreSQL connection pool, hands the callback a pool-backed `Db`, and closes the pool on exit; handlers cannot close a borrowed `Db`. By default (`PoolConfig.connectLazy := true`), connections are established lazily on first use rather than at startup; set `connectLazy := false` to verify connectivity eagerly.
- `Db.withTx` / `Db.withTxIf` on a pool-backed handle open a PostgreSQL transaction, commit (or roll back) on every exit path, and hand the callback a `Db` backed by that transaction.
- Calling the same combinators on that transactional handle opens a nested `SAVEPOINT` / `RELEASE SAVEPOINT` / `ROLLBACK TO SAVEPOINT` instead.

> [!WARNING]
> Don't store a `Db` anywhere except the `AppState` field that `SetState` swaps. Take it as a handler or function argument instead. A `Db` captured in a closure or a service object built at startup stays on the pool during a batch transaction. Its reads miss the transaction's uncommitted writes, its writes commit even if the batch rolls back, and a write to a row the transaction has locked waits on that lock until a timeout fires. The types can't catch this, because both cases are `Db`. Use [service database bindings](service-databases.md) for request-time access, including [permission checks](permissions.md#practical-caveats).

## Isolated Test Databases (`AppFrame.FFI.PgtestServer`)

`AppFrame.FFI.PgtestServer.start` ([AppFrame/FFI/PgtestServer.lean](../AppFrame/FFI/PgtestServer.lean)) starts or attaches to a shared `postgres:18` Podman container, creates a fresh `test_<pid>_<ts>_<n>` schema, and returns a connection URL with `search_path` pinned to that schema. Multiple tests and pools can run concurrently in the same process or across processes without interfering with each other's tables.

## Runnable Examples

- `lake exe example-sqlx-minimal` ([ExampleSQLxMinimal/Main.lean](../ExampleSQLxMinimal/Main.lean)) — connects via `PgtestServer.start` (or `DATABASE_URL`) and runs a parameterized `Db.query`.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — combines `HTTP`, `AppState`, and `AppFrame.Db`.
- See [http-server.md](http-server.md) for route definitions and [transactional-batching.md](transactional-batching.md) for `POST /api/batch`.
