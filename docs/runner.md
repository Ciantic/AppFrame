# Runner & SQLx

`AppFrame.Runner` provides the native Rust runtime bindings for Lean 4, backed by a single consolidated static library crate (`runner_ffi`).

## Architecture

- **`lean_ffi`** (`AppFrame/Runner/crates/lean_ffi`): Lightweight C/Rust FFI helpers compiled against `<lean/lean.h>`, supporting borrowed/owned Lean values, `UInt64` boxing, external objects (`LeanExternalClass`), and multi-threaded `IO` callbacks (`LeanShared`).
- **`http_server`** (`AppFrame/Runner/crates/http_server`): Axum HTTP server exposed via `AppFrame.Runner.HTTPServer`.
- **`sqlx_lean_lib`** (`AppFrame/Runner/crates/sqlx_lean_lib`): PostgreSQL pool, transaction, and parameterized query execution exposed via `AppFrame.Runner.SQLx`.
- **`pgtest-server`** (`AppFrame/Runner/crates/pgtest-server`): Shared Podman-based PostgreSQL 18 test container with per-call isolated schemas, exposed via `AppFrame.Runner.PgtestServer`.
- **`runner_ffi`** (`AppFrame/Runner/crates/runner_ffi`): Thin `staticlib` crate re-exporting all `extern "C"` FFI symbols from `http_server`, `sqlx_lean_lib`, and `pgtest-server` so Lake links a single Rust archive (`librunner_ffi.a`).

## `AppFrame.Runner.SQLx`

`SQLx` exposes explicit connection pool and transaction handles backed by `sqlx::PgPool` and a Tokio transaction actor:

- **Pools**: `SQLx.connect` / `SQLx.withPool` accept `PoolConfig` (`maxConnections`, `minConnections`, `acquireTimeoutMs`, `idleTimeoutMs`) and return an opaque `SQLx.Pool` managed as a Lean external object (`Arc`/drop finalizer + explicit `Pool.close`).
- **Queries & Statements**:
  - `Pool.query (sql : String) (params : Array SqlParam := #[]) : IO String` returns rows serialized as a JSON array string.
  - `Pool.execute (sql : String) (params : Array SqlParam := #[]) : IO UInt64` returns `rows_affected`.
- **Transactions**: `Pool.begin` / `Pool.withTx` provide an opaque `SQLx.Tx` handle (`Tx.query`, `Tx.execute`, `Tx.commit`, `Tx.rollback`). `Pool.withTx` commits on normal return and rolls back automatically on error (or if dropped without committing).
- **Typed Parameters (`SqlParam`)**: `.null`, `.bool`, `.int32`, `.int64`, `.float64`, `.text`, `.uuid`, `.timestamptz`, `.jsonb`.
- **Column Decoding**: Decodes `BOOL`, `INT2`/`INT4`/`INT8`, `FLOAT4`/`FLOAT8`, `NUMERIC` (string), `JSON`/`JSONB`, text types, `UUID`, `TIMESTAMP`/`TIMESTAMPTZ`/`DATE`/`TIME`, `INTERVAL` (`{ months, days, microseconds }`), `BYTEA` (`\x...`), and array types (`TEXT[]`, `VARCHAR[]`, `INT4[]`, `INT8[]`, `BOOL[]`, `UUID[]`).

## Testing with `PgtestServer`

`PgtestServer.start` starts or attaches to a shared `postgres:18` Podman container, creates an isolated `test_<pid>_<ts>_<n>` schema, and returns a connection URL with `?options=-c%20search_path%3D<schema>%2Cpublic`. Because each `SQLx.Pool` is independent, multiple isolated schemas can be used concurrently inside the same Lean process as well as across parallel test processes.
