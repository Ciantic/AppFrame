# Runner & SQLx

`AppFrame.Runner` provides the native Rust runtime bindings for Lean 4, backed by a single consolidated static library crate (`runner_ffi`).

## Architecture

- **`lean_ffi`** (`AppFrame/Runner/crates/lean_ffi`): Lightweight C/Rust FFI helpers compiled against `<lean/lean.h>`, supporting borrowed/owned Lean values, `UInt64` boxing, external objects (`LeanExternalClass`), and multi-threaded `IO` callbacks (`LeanShared`).
- **`http_server`** (`AppFrame/Runner/crates/http_server`): Axum HTTP server exposed via `AppFrame.Runner.HTTPServer`.
- **`sqlx_lean_lib`** (`AppFrame/Runner/crates/sqlx_lean_lib`): PostgreSQL pool, transaction, and parameterized query execution exposed via `AppFrame.Runner.SQLx`.
- **`pgtest-server`** (`AppFrame/Runner/crates/pgtest-server`): Shared Podman-based PostgreSQL 18 test container with per-call isolated schemas, exposed via `AppFrame.Runner.PgtestServer`.
- **`runner_ffi`** (`AppFrame/Runner/crates/runner_ffi`): Thin `staticlib` crate re-exporting all `extern "C"` FFI symbols from `http_server`, `sqlx_lean_lib`, and `pgtest-server` so Lake links a single Rust archive (`librunner_ffi.a`).

## `AppFrame.Runner.State`

`AppFrame.Runner.State` provides HTTP-agnostic dependency injection and scoped resource acquisition for application state structs:

- **`AppFrame.Runner.State.FromState (S : Type) (α : Type)`**: Pure extraction of a dependency `α` from `S` (`fromState : S → α`). Includes a low-priority reflexive instance `FromState S S`.
- **`AppFrame.Runner.State.WithState (S : Type) (α : Type)`**: Scoped acquisition of a dependency `α` from `S` (`withState : S → (α → IO β) → IO β`), allowing setup/teardown around an action (such as opening and committing/rolling back a transaction). Includes a low-priority fallback from `[FromState S α]`.
- **`deriving AppFrame.Runner.State.FromState`**: Generates `FromState` instances for every non-dependent field whose type is unique within the structure. Fields whose type appears more than once are skipped so overlapping instances are never generated; wrap duplicate types (such as primary vs. read-replica pools) in distinct structures.
- **`deriving AppFrame.Runner.SQLx.WithTxNestable`** (`AppFrame.Runner.State.SQLx`): Explicit opt-in derivation of `AppFrame.Runner.State.WithState S AppFrame.Runner.SQLx.TxNestable` for a state structure `S`:
  - If `S` has a unique `AppFrame.Runner.SQLx.TxNestable` field, derives `AppFrame.Runner.State.WithState S AppFrame.Runner.SQLx.TxNestable` passing `s.<field>` directly (so `withTx` inside the handler opens a nested `SAVEPOINT` if already in a transaction).
  - Otherwise, if `S` has a unique `AppFrame.Runner.SQLx.Pool` field, derives `AppFrame.Runner.State.WithState S AppFrame.Runner.SQLx.TxNestable` using `AppFrame.Runner.SQLx.TxNestable.fromPool s.<field>` (queries run on the pool without starting a transaction unless `withTx` is called).
  - Otherwise, fails at compile time on the `deriving` clause.

## `AppFrame.Runner.HTTPServer`

`AppFrame.Runner.HTTPServer` wraps Axum with a state-parameterized router and typeclass-based dependency injection for route handlers, without coupling directly to `AppFrame.Runner.SQLx` or other resource crates.

### Server, Routes, and State

- **`Handler (S : Type)`**: `S → Request → IO Response`.
- **`Route (S : Type)`**: `{ method : String, path : String, handler : Handler S }`.
- **`RouteExt (S : Type) (I : Type)`**: Explicit route lifecycle stages (`beforeValidation`, `validate`, `afterValidation`, `handle`) compiled into `Route S` via `RouteExt.toRoute` / `Server.addRouteExt`.
- **`Server (S : Type)`**: Holds `state : S` and `routes : Array (Route S)`.
  - `Server.new : Server Unit` creates a stateless server (`state := ()`).
  - `Server.withState (state : S) : Server S` creates a server bound to application state `state`.
  - `Server.addRoute`, `Server.addRoutes`, `Server.route`, `Server.get`, `Server.post`, `Server.getPure`, and `Server.postPure` register routes while preserving `server.state`.
  - `Server.serve (addr := "127.0.0.1:3000")` binds `server.state` into each route handler closure and starts the Axum runtime.

### Request Extraction (`FromRequest`)

Handlers declare only the dependencies they need as parameters, without coupling to a concrete `AppState` type:

- **`FromRequest (S : Type) (α : Type)`**: Scoped CPS extractor (`withExtracted : S → Request → (α → IO Response) → IO Response`). Built-in instances provide:
  - `FromRequest S Request` (passes the incoming `Request`).
  - `FromRequest S α` from `[AppFrame.Runner.State.WithState S α]` (low-priority universal bridge to `AppFrame.Runner.State`).
  - Custom extractors can short-circuit by returning a `Response` (for example, `400` or `401`) without calling the continuation `k`.
- **Sharing `AppFrame.Runner.SQLx.Pool` across requests**: `AppFrame.Runner.SQLx.Pool` is an `Arc`-backed `LeanExternalClass` (`sqlx::PgPool`), and `http_server_serve` promotes each route closure via `LeanShared` (`lean_mark_mt`). Extracting `AppFrame.Runner.SQLx.Pool` from `AppState` shares the pool handle across Tokio worker threads with no explicit clone FFI call.

### Route & Codec Attribute (`@[http_route ...]`)

- **`@[http_route (json|text)? <method> "/path"]`**: Derives `<decl>.routeExt : ... → RouteExt S I`, `<decl>.handler : ... → Handler S`, and `<decl>.route : ... → Route S` in a single attribute. External guard attributes can attach `beforeValidation` and `afterValidation` stages to `<decl>.routeExt` via `AppFrame.Runner.HTTPServer.registerRouteGuard`.
  - **Codec** (optional, defaults to `json`):
    - `text`: Returns `Response.text` for functions returning `String` or `IO String`, synthesizing `[FromRequest S Tᵢ]` for all explicit parameters (unless overridden with `@[http_query_param ...]` or `@[http_body_param ...]`).
    - `json` (default): Returns `Response.json` for functions returning `α` or `IO α` (requiring `[Lean.ToJson α]`), synthesizing `[FromRequestBody S Tᵢ]` for all explicit parameters (unless overridden with `@[http_query_param ...]`).
  - **Parameter source attributes**:
    - `@[http_query_param <param>]`: Extracts `<param>` via `FromRequestQuery S Tᵢ` (defaulting to `FromQuery` + `Validatable`). Custom query encodings can implement `FromRequestQuery` (or `FromQuery`) directly.
    - `@[http_body_param <param>]`: Explicitly extracts `<param>` via `FromRequestBody S Tᵢ` (useful for symmetry or for decoding a request body on a `text` route).
  - **JSON body extraction & validation**: For `json` routes, any parameter that does not resolve via `FromRequest S Tᵢ` (`Request` or `AppFrame.Runner.State.WithState S Tᵢ`) is decoded from `req.body` as JSON (`400 Bad Request` with `{"error": "invalid_json", "message": ...}` on parse/decode failure) and validated via `AppFrame.Common.Validation.Validatable` (`422 Unprocessable Entity` with `{"error": "validation_failed", "details": [...]}` on validation failure).
  - **Method**: Case-insensitive HTTP method (`get`, `post`, `put`, `delete`, `patch`).
- If a route requires a dependency not present in `AppState`, `Server.addRoute` fails at compile time with a typeclass synthesis error.

### Example & Executables

```lean
structure AppState where
  db : AppFrame.Runner.SQLx.Pool
  deriving AppFrame.Runner.State.FromState, AppFrame.Runner.SQLx.WithTxNestable

@[http_route text get "/health"]
def health : String :=
  "ok"

@[http_route text get "/example-query-db"]
def exampleQueryDb (tx : AppFrame.Runner.SQLx.TxNestable) : IO String :=
  tx.query "SELECT $1 AS greeting" #[.text "Hello from HTTP + AppFrame.Runner.SQLx.TxNestable!"]

@[http_route get "/db-info"]
def dbInfo (req : AppFrame.Runner.HTTPServer.Request) (pool : AppFrame.Runner.SQLx.Pool) : IO DbInfo := ...

-- In main:
AppFrame.Runner.SQLx.withPool url fun pool => do
  let state : AppState := { db := pool }
  let server := AppFrame.Runner.HTTPServer.Server.withState state
    |>.addRoute health.route
    |>.addRoute exampleQueryDb.route
    |>.addRoute dbInfo.route
  server.serve "127.0.0.1:3000"
```

- `lake exe example-http-minimal` ([ExampleHttpMinimal/Main.lean](../ExampleHttpMinimal/Main.lean)) — minimal stateless HTTP server.
- `lake exe example-sqlx-minimal` ([ExampleSQLxMinimal/Main.lean](../ExampleSQLxMinimal/Main.lean)) — minimal `AppFrame.Runner.SQLx.Pool` + `AppFrame.Runner.PgtestServer` query.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — HTTP server with `AppState`, `deriving AppFrame.Runner.State.FromState, AppFrame.Runner.SQLx.WithTxNestable`, `AppFrame.Runner.SQLx.Pool`, `AppFrame.Runner.SQLx.TxNestable`, and `AppFrame.Runner.PgtestServer` (or `DATABASE_URL`).

## `AppFrame.Runner.SQLx`

`AppFrame.Runner.SQLx` exposes explicit connection pool and transaction handles backed by `sqlx::PgPool` and a Tokio transaction actor:

- **Pools**: `AppFrame.Runner.SQLx.connect` / `AppFrame.Runner.SQLx.withPool` accept `PoolConfig` (`maxConnections`, `minConnections`, `acquireTimeoutMs`, `idleTimeoutMs`) and return an opaque `AppFrame.Runner.SQLx.Pool` managed as a Lean external object (`Arc`/drop finalizer + explicit `Pool.close`).
- **Queries & Statements**:
  - `Pool.query (sql : String) (params : Array SqlParam := #[]) : IO String` returns rows serialized as a JSON array string.
  - `Pool.execute (sql : String) (params : Array SqlParam := #[]) : IO UInt64` returns `rows_affected`.
- **Transactions**:
  - `Pool.withTx` / `TxNestable` provide a nestable transaction handle (`TxNestable.fromPool`, `TxNestable.query`, `TxNestable.execute`, `TxNestable.withTx`) that hides `commit`/`rollback`. `Pool.withTx` commits on normal return and rolls back automatically on error (or if dropped without committing). When backed by a `Pool`, queries run on the pool without starting a transaction until `withTx` is called; nested `withTx` calls use PostgreSQL `SAVEPOINT` / `RELEASE SAVEPOINT` / `ROLLBACK TO SAVEPOINT`.
- **Typed Parameters (`SqlParam`)**: `.null`, `.bool`, `.int32`, `.int64`, `.float64`, `.text`, `.uuid`, `.timestamptz`, `.jsonb`.
- **Column Decoding**: Decodes `BOOL`, `INT2`/`INT4`/`INT8`, `FLOAT4`/`FLOAT8`, `NUMERIC` (string), `JSON`/`JSONB`, text types, `UUID`, `TIMESTAMP`/`TIMESTAMPTZ`/`DATE`/`TIME`, `INTERVAL` (`{ months, days, microseconds }`), `BYTEA` (`\x...`), and array types (`TEXT[]`, `VARCHAR[]`, `INT4[]`, `INT8[]`, `BOOL[]`, `UUID[]`).

## Testing with `AppFrame.Runner.PgtestServer`

`AppFrame.Runner.PgtestServer.start` starts or attaches to a shared `postgres:18` Podman container, creates an isolated `test_<pid>_<ts>_<n>` schema, and returns a connection URL with `?options=-c%20search_path%3D<schema>%2Cpublic`. Because each `AppFrame.Runner.SQLx.Pool` is independent, multiple isolated schemas can be used concurrently inside the same Lean process as well as across parallel test processes.
