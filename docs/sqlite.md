# Using SQLite

SQLite lets you run a repository against a local file or a fresh in-memory database. The same Lean model can also target PostgreSQL. Choose the dialect when opening the pool and use the handle’s `db.target` to plan the schema and queries.

Start with [the runnable task example](../ExampleSqliteMinimal/Main.lean). It inserts two rows, then deliberately submits a stale version to demonstrate rollback.

```sh
lake exe example-sqlite-minimal
```

## Open a pool and apply the schema

```lean
import AppFrame
import AppFrame.Planning
import AppFrame.SQLx
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Queryable.Db

-- Open an in-memory or file-backed SQLite database:
SQLx.withPool "sqlite::memory:" (target := .sqlite) fun db => do
  let stmts ← IO.ofExcept <|
    (Planning.emitSchemaStatements db.target [Sql.Table.schema TaskItem]).mapError (IO.userError ∘ toString)
  for stmt in stmts do
    discard <| db.execute stmt
  let rows ← db.insertReturning (M := TaskItem) #[{ title := "Ship SQLite" }]
  ...
```

The SQLite dialect can issue several statements for a single call to `insertReturning`. AppFrame runs them together in one transaction. See [why each dialect builds its own SQL](database-design.md) for a comparison with PostgreSQL.

## Semantic Defaults (`@[db_default ...]`)

Because PostgreSQL and SQLite have different built-in SQL functions (PostgreSQL has `uuidv7()` and `now()`; SQLite does not have native UUIDv7 or microsecond transaction timestamps), column defaults are declared semantically instead of as raw SQL strings:

- **Built-in semantic defaults:** `literal "draft"`, `literal 0`, `literal true`, `now`, `uuidV7`
- **Application-side generators:** `app myGenerator` where `myGenerator : IO α` is type-checked at compile time against the column's Lean type
- **Per-backend overrides:** `byBackend (postgres := sql "clock_timestamp()::text", sqlite := app nextTimestamp)`
- **Unsetting an inherited default on a table field:** `@[db_default (id := none)]`

```lean
def nextToken : IO String := pure "tok-1"

@[db_default (
  status := literal "draft",
  token := app nextToken,
  receivedAt := byBackend (postgres := sql "clock_timestamp()::text", sqlite := app nextToken)
)]
structure Receipt where
  id : Primitives.UuidV7
  status : String
  token : String
  receivedAt : String
  createdAt : Primitives.CreatedAt
  deriving DbTable, DbKeys, DbInsertable
```

### When generators run

Planning (`planInsert`, `planPatch`, `planMerge`) is pure and **never** calls `IO` generators. Generators run only at execution time (`executeWritePlan`), strictly for omitted cells, in input-row and field order, inside the write transaction before any SQL executes:

- Reusing a compiled plan generates fresh values on each run.
- `now` on SQLite captures one UTC timestamp per outer transaction and shares it across all statements and nested savepoints in that transaction (matching PostgreSQL's `transaction_timestamp()`).
- If a generator throws or returns an invalid value, no SQL runs and HTTP routes return a sanitized `500` without leaking generated values or exception text.
- Columns whose default is application-generated emit no SQL `DEFAULT` clause in SQLite DDL; direct SQL inserts outside AppFrame must supply them explicitly.

## Backend-Specific Subqueries (`@[db_subquery ...]`)

Subquery-backed `DbQueryable` models declare per-backend SQL explicitly:

```lean
@[db_order (totalSum, tiebreaker := [orgId]),
  db_query_ops { orgId : (eq, any), totalSum : (gte, lte) },
  db_subquery (
    postgres := "SELECT \"orgId\", COALESCE(SUM(\"total\"), 0)::BIGINT AS \"totalSum\" FROM \"orders\" GROUP BY \"orgId\"",
    sqlite   := "SELECT \"orgId\", COALESCE(SUM(\"total\"), 0) AS \"totalSum\" FROM \"orders\" GROUP BY \"orgId\""
  )]
structure OrgTotals where
  orgId : OrgId
  totalSum : Int64 := 0
  deriving Payload, DbQueryable
```

If a model omits the `sqlite` branch (like a PostgreSQL-only reporting query), planning or registering a SQLite route for it fails immediately with `PlanError.missingSubqueryVariant`.

## SQLite Storage Encoding & Limits

SQLite tables are emitted as `STRICT` tables with explicit `NOT NULL` on primary key columns and `CHECK` constraints where SQLite's type system is looser than Lean's:

| Logical type | SQLite storage | Constraint / notes |
|---|---|---|
| `Bool` | `INT` (`0` / `1`) | `CHECK (col IN (0, 1))` |
| `Int16` / `Int32` / `Int64` | `INT` | Range `CHECK` on `Int16` and `Int32` |
| `Decimal p s` | `INT` (scaled `Int64`) | Requires `1 <= p <= 18` and `0 <= s <= p`; wider decimals are rejected at DDL/plan time |
| `Timestamp` (`CreatedAt`, `UpdatedAt`, `DeletedAt`) | `INT` | Signed UTC epoch microseconds (supports pre-epoch dates) |
| `PlainDate` / `PlainTime` / `PlainDateTime` | `TEXT` | Fixed-width canonical ISO strings for lexicographic ordering |
| `UuidV7` | `TEXT` | Lowercase canonical UUID |
| `Json` / `Jsonb` | `TEXT` | Compact JSON with `CHECK (json_valid(col))`; JSON `"null"` is distinct from SQL `NULL` |
| 1D typed arrays (`List T`, `Array T`) | `TEXT` | Compact JSON array with `CHECK (json_valid(col) AND json_type(col) = 'array')` |

### Unsupported PostgreSQL features on SQLite

Attempting to emit DDL, plan a query, or register a route for any of these on `.sqlite` returns `Except.error (PlanError ...)` before execution:

- Schema namespaces (`TableSchema.schemaName := some "..."`) and Row-Level Security (`rlsEnabled := true`)
- PostgreSQL-only types (`interval`, `money`, `inet`, `cidr`, `tsvector`, geometric types, `Decimal` with `p > 18`)
- Query operators `like` and JSON/collection operators (`contains`, `overlaps`, `containsAll` on arrays/JSON) — `isNull` is supported
- `ON DELETE SET DEFAULT` on a foreign key whose column uses an application-generated default

## Connection Pools, Transactions, and `busy` (HTTP 503)

- **URL validation:** `SQLx.withPool url (target := .sqlite)` requires a `sqlite:` URL (`sqlite::memory:`, `sqlite:path/to/app.db`, or `sqlite:///abs/path.db`). Passing a `postgres://` URL with `(target := .sqlite)` (or vice versa) fails immediately.
- **Pool defaults:** File-backed SQLite pools default to 4 connections, `PRAGMA foreign_keys = ON`, `busy_timeout = 5000ms`, and `createIfMissing := false` (pass `createIfMissing := true` to create a new database file). In-memory `:memory:` pools are pinned to 1 non-evicting connection so the schema persists across queries.
- **Write transactions:** Outer SQLite transactions open with `BEGIN IMMEDIATE` so write-lock contention surfaces immediately rather than deadlocking mid-transaction. Nested `withTx` calls use `SAVEPOINT` / `RELEASE` / `ROLLBACK TO`.
- **Contention (`503 Service Unavailable`):** When a write transaction exceeds `busyTimeoutMs`, SQLx classifies `SQLITE_BUSY` / `SQLITE_LOCKED` into `.busy` (mapped to HTTP `503` by repository routes) without silently retrying.

## Mixing PostgreSQL and SQLite in One App

Because every `Db` handle carries its own `target : Sql.Dialect` and every repository route declares `(target := ...)`, an application can hold both a PostgreSQL pool and a SQLite pool (or multiple PostgreSQL pools) in its state, mounting routes bound to each target on the same `Api.Router`. Use `Router.addRouteE` to ergonomically thread `Except PlanError` route registration.
