# Future: SQLx & Runner Runtime

Suggestions for evolving `AppFrame.Runner.SQLx`, `sqlx_lean_lib`, and the Rust FFI runner crates beyond the current proof of concept.

## 1. Replace the Global Pool with Explicit `SQLx.Pool` Handles

Currently `sqlx_lean_lib` stores a single `OnceLock<PgPool>` global, which means:
- `SQLx.init` can only be called once per Lean process.
- Multiple tests inside one executable cannot each open a pool to their own isolated schema.
- The pool cannot be closed or reconfigured at runtime.

Two clean ways to expose an opaque `SQLx.Pool` handle to Lean:

1. **Lean external objects (`lean_alloc_external`)** *(recommended)*:
   - Wrap `Arc<PgPool>` in a `lean_external_class` whose finalizer drops the `Arc`.
   - Declare `opaque Pool : Type` in Lean; Lean's reference counting automatically closes/drops the pool when no references remain.
2. **Rust-side handle table (`u64` IDs)**:
   - Store pools in a `Mutex<HashMap<u64, PgPool>>` and pass an opaque ID to Lean, paired with `SQLx.withPool (url : String) (f : Pool → IO α) : IO α` (bracket pattern) so pools are closed deterministically even on exceptions.

## 2. Transactions

Because `SQLx.query` borrows any connection from `PgPool`, `BEGIN` / `COMMIT` / `ROLLBACK` statements cannot safely span multiple `SQLx.query` calls.

- Add an opaque `SQLx.Tx` handle (or `SQLx.withTx (pool : Pool) (f : Tx → IO α) : IO α`) backed by a dedicated Tokio task that owns `sqlx::Transaction<'static, Postgres>` and receives `Query` / `Execute` / `Commit` / `Rollback` commands over a channel.
- `withTx` commits on normal return and rolls back automatically if `f` throws or `Tx` is dropped without committing.
- This is also a prerequisite for multi-operation `/batch` endpoints (see [Codegen, Auth, Batching & Primitives](codegen-and-runtime.md)).

## 3. Typed Bind Parameters & Extended Column Decoding

Currently `SQLx.query` accepts `Array String`, which requires explicit SQL casts (`$1::int4`, `$2::uuid`) when PostgreSQL cannot infer parameter types as `TEXT`.

- **Parameters**: Replace `Array String` with a `SqlParam` inductive (or tagged JSON representation) covering `null`, `bool`, `int32`, `int64`, `float64`, `text`, `uuid`, `timestamptz`, and `jsonb`, binding each with its native `sqlx` type.
- **Result decoding**: Extend `decode_column` in `sqlx_lean_lib` for types used by `AppFrame.Postgres`:
  - `NUMERIC` / `DECIMAL` (via `sqlx` `rust_decimal` feature, serialized as string or fixed-point integer to preserve precision).
  - Array types (`_text`, `_int4`, `_int8`, `_uuid`).
  - `INTERVAL`, `INET`/`CIDR`.

## 4. `execute` and Pool Configuration

- Add `SQLx.execute (pool : Pool) (sql : String) (params : Array SqlParam := #[]) : IO UInt64` returning `rows_affected` for `INSERT`/`UPDATE`/`DELETE` statements that do not use `RETURNING` (e.g., optimistic concurrency checks where `0` rows affected means a version conflict).
- Accept a `PoolConfig` struct (`maxConnections`, `minConnections`, `acquireTimeoutMs`, `idleTimeoutMs`) in `SQLx.connect` instead of relying solely on `PgPoolOptions::new()` defaults.

## 5. Consolidate Rust `staticlib` Crates

Right now `http_server`, `sqlx_lean_lib`, and `pgtest-server` are each separate `staticlib` targets invoked independently by Lake:
- Parallel `lake build` jobs contend on Cargo's package/build directory lock.
- Each `staticlib` links its own duplicate copy of `std`, `tokio`, and `lean_ffi` into Lean executables.

Keeping `http_server`, `sqlx_lean_lib`, and `pgtest-server` as normal Rust `rlib` crates and exposing a single thin umbrella `staticlib` crate (e.g. `appframe_runner_ffi`) gives one Cargo build, one static archive, smaller binaries, and faster linking.

## 6. Parallel In-Process Testing

`pgtest-server` already creates an isolated `test_<pid>_<ts>_<n>` schema per `PgtestServer.start` call, and shares a single Postgres container across parallel test processes. Once `SQLx.Pool` handles replace the global `OnceLock<PgPool>`, individual Lean test cases inside a single test runner can also run concurrently in their own schemas via `PgtestServer.start` + `SQLx.withPool`.
