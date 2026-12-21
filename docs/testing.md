# Testing

Tests in `AppFrame` are organized into sibling test libraries — `AppFrameTests/` for the core framework and `ExampleBackend/InvoicingServiceTests/` for the example service — rather than living inside the production `AppFrame/` and `ExampleBackend/InvoicingService/` trees.

This boundary solves three practical problems:

- **Clean production namespaces**: Test-only `public` types (such as sample `public inductive` types used to verify deriving handlers) stay in `AppFrameTests.*` instead of leaking into `AppFrame.*`.
- **Fast `lake build` and removable examples**: Neither test library is marked `@[default_target]` in [lakefile.lean](../lakefile.lean), so `lake build` skips tests. Because `ExampleBackend.InvoicingServiceTests` is a separate executable (`invoicing-service-tests`), deleting `ExampleBackend/InvoicingService` does not break `lake test`.
- **Single-process execution with unit/DB and backend separation**: [AppFrameTests/Main.lean](../AppFrameTests/Main.lean) compiles all core suites into one `@[test_driver]` binary. Pure unit suites (`@[test]`), `--list`, and SQLite-only runs (`--db --backend sqlite`) never start PostgreSQL. Shared DB suites (`@[test db]`) run against both SQLite (`sqlite::memory:`) and a single shared `PgtestServer` PostgreSQL instance unless narrowed with `--backend`.

## Running Tests

```bash
# Run all core framework tests (unit + SQLite + PostgreSQL)
lake test

# Run only pure / in-process unit tests (skips DB startup)
lake test -- --unit

# Run only SQLite integration tests (skips PgtestServer startup)
lake test -- --db --backend sqlite

# Run only PostgreSQL integration tests
lake test -- --db --backend postgres

# Run all DB integration tests (SQLite + PostgreSQL)
lake test -- --db

# Print every matching test and its description without starting any DB
lake test -- --list

# Filter by case-insensitive substring of "<SuiteName>.<caseName>" or "<SuiteName>[<backend>].<caseName>"
lake test -- --unit Zod
lake test -- --db --backend sqlite Defaults
lake test -- --unit --list Insertable

# Run the standalone InvoicingService example tests (supports the same flags)
lake exe invoicing-service-tests
```

## How Tests Are Registered

Each test is an ordinary `public def` tagged with `@[test]`:

```lean
-- `test` + lowerCamelCase; the displayed name drops the `test` prefix.
@[test "Single-column PK inserts apply defaults and encode optionals as null."]
public def testSinglePkInsertAndJson : IO Unit := do
  let ins : TOrder.Insert := { tenantId := tenantId }
  assertEq "default total" ins.total 0
```

The declaration is the single source of truth:

| displayed piece | derived from |
|---|---|
| case name | declaration name minus the `test` prefix (`testSinglePkInsertAndJson` → `singlePkInsertAndJson`) |
| description | the string argument to `@[test "..."]` |
| suite | the enclosing namespace, with `AppFrameTests.` mapped to `AppFrame.` |
| unit vs DB | `@[test]` (unit), `@[test db]` (SQLite + PostgreSQL), `@[test db postgres]`, `@[test db sqlite]` |
| suite list | collected from the environment by `#collectTests` |

That is why test modules mirror production namespaces: `AppFrameTests.Repository.Insertable` maps to suite `AppFrame.Repository.Insertable`, and moving the file/namespace moves the suite with it. A non-lowerCamelCase declaration name or a duplicate `(suite, unit/DB, name)` fails at compile time instead of silently producing an odd filter target.

Descriptions come from the attribute string rather than the declaration docstring on purpose: in Lean's module system, imported docstrings are not exported to consumer modules, so `#collectTests` cannot read them back from `.olean` files.

[AppFrameTests/Main.lean](../AppFrameTests/Main.lean) imports the test modules and then runs `#collectTests` once; it no longer maintains hand-written suite lists.

The standalone `ExampleBackend.InvoicingServiceTests` library still constructs `TestSuite`/`TestCase` values directly; that API remains supported.

## Directory Layout

```text
AppFrameTests/
├── Main.lean                  -- @[test_driver] entry point, #collectTests, PgtestServer lifecycle
├── Harness.lean               -- TestCase, TestSuite, @[test], #collectTests, assertions
├── DbHarness.lean             -- parseRows, expectField, expectCol for SQLx / JSON assertions
├── Primitives.lean            -- AppFrame.Primitives
├── Json.lean                  -- AppFrame.Json
├── Validation.lean            -- AppFrame.Validation
├── Schema.lean                -- AppFrame.Schema (SchemaExpr, SchemaRegistry)
├── SDK/
│   ├── Zod.lean               -- AppFrame.SDK.Zod
│   ├── JsonSchema.lean        -- AppFrame.SDK.JsonSchema
│   └── TypeScript.lean        -- AppFrame.SDK.Spec + AppFrame.SDK.TypeScript
├── InductivePrimitives.lean   -- Inductive deriving DbColumn / Payload (enum + tagged union)
├── Postgres.lean              -- Pure SqlColumn .postgres / SqlRow (no DB)
├── SqlColumnOverride.lean     -- Per-backend SqlColumn overrides (unit + Postgres + SQLite)
├── FFI/
│   └── RegEx.lean             -- RegEx FFI + Validation.pattern (no DB)
├── State.lean                 -- FromState / SetState / WithCtx (no DB)
├── HTTP.lean                  -- In-process @[http_route] / Route / query & body tests (no DB)
├── Repository/
│   ├── Queryable.lean         -- Queryable builders, wire format, SQL rendering (no DB)
│   ├── Queryable/
│   │   ├── SQLx.lean          -- [db] query execution, includes, projections
│   │   └── HTTP.lean          -- Query route metadata (no DB) + [db] end-to-end routes
│   ├── Insertable.lean        -- Insert plans, keys, schema (no DB)
│   └── Insertable/
│       ├── SQLx.lean          -- [db] batch inserts, constraints, savepoints
│       └── HTTP.lean          -- Insert route metadata (no DB) + [db] status/permission matrix
├── SQLx.lean                  -- [db] Db pool/transaction handles, savepoints, DI, isolated pools
├── Batching.lean              -- [db] /$batch validation, forwarding, commits, savepoint rollbacks
└── UserService/
    ├── Models.lean            -- Tenant, User, Role, Membership, UserSession (no DB)
    ├── Permissions.lean       -- Pure/mock Permission, OwnerTenantIds, extractors, attributes (no DB)
    └── Permissions/SQLx.lean  -- [db] membershipPermissionChecker end-to-end against PgtestServer

ExampleBackend/InvoicingServiceTests/
├── Main.lean                  -- Standalone runner reusing AppFrameTests.Harness
├── Primitives.lean            -- Money, TaxRate, IDs
├── Models.lean                -- Models, WithIncludes relations, InvoiceSent cross-field validation
├── Postgres.lean              -- Table schemas and DDL emission
└── Mockdata.lean              -- [db] seeded query/batch fixtures
```

`ExampleBackend.InvoicingServiceTests` imports `AppFrameTests.Harness` directly (a one-way dependency, mirroring `ExampleBackend` → `AppFrame`) so both test executables share the same assertions, filtering, and reporting.

## How to Add a Test

### Choosing where it belongs

- **Pure or in-process core tests** go in the `AppFrameTests/` module that mirrors the production namespace. If an HTTP or permission feature does not genuinely need PostgreSQL, test it in-process with a minimal mock state struct so it stays in a `--unit` suite.
- **PostgreSQL integration tests** live in the same module (or a `SQLx`-mirroring submodule) but use `@[test db]`, so they only run under `--db`.
- **Example or application-specific tests** go in a sibling `<Service>Tests/` library with its own `Main.lean` and `lean_exe`, never inside `AppFrameTests/`.

### Adding a unit test

1. Add a `public def` tagged with `@[test]` in the module whose namespace mirrors the production module:

```lean
module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.MyFeature

open AppFrameTests.Harness

@[test "Basic arithmetic still works."]
public def testAddition : IO Unit := do
  assertEq "basic math" (1 + 1) 2

end AppFrameTests.MyFeature
```

2. Import the module in [AppFrameTests/Main.lean](../AppFrameTests/Main.lean). There is no suite list to edit — `#collectTests` picks the test up automatically. No `lakefile.lean` changes are needed.

### Adding a DB test

DB tests receive a `AppFrame.Db` handle and use `@[test db]` (runs on both SQLite and PostgreSQL), `@[test db postgres]`, or `@[test db sqlite]`:

```lean
@[test db "Queries return one row with the expected column."]
public def testQuery (db : AppFrame.Db) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [AppFrame.Sql.Table.schema MyModel]
  let rows ← db.query "SELECT 1 AS ok"
  expectCol "query" rows[0]! "ok" (1 : Int64)
```

`#collectTests` wraps DB cases so they are called with each selected backend pool. Prefer `DbHarness.resetTables` (which emits backend-appropriate DDL via `Planning.emitSchemaStatements db.target`) so tests run identically on both SQLite and PostgreSQL.

## Practical Caveats & Conventions

- **PostgreSQL only starts when needed**: `--unit`, `--list`, `--db --backend sqlite`, and filters that only match unit or SQLite tests never start `PgtestServer`.
- **`--list` shows descriptions**: `lake test -- --unit --list` prints `suite.case — description` without running tests, which is the quickest way to review naming and coverage.
- **Empty filter matches fail loudly**: `runSuites` in [AppFrameTests/Harness.lean](../AppFrameTests/Harness.lean) throws an error if zero tests match a filter, so misspelled suite or case names cannot pass silently.
- **Descriptions are not docstrings**: pass prose to `@[test "..."]`. A plain docstring on the declaration is still fine for editors, but the harness cannot export and re-read it from imported modules.
- **`assertThrows` with `throw`**: Because `throw` is polymorphic in its return type, annotate `assertThrows (α := Unit) "label" do ...` when the action body ends in `throw`.
- **Lean `module` visibility**: Test modules need `public import AppFrameTests.Harness` (and `public import AppFrame.Db` when a `Db` appears in a `public` signature). If a test module defines `public inductive` types to test deriving handlers (like [InductivePrimitives.lean](../AppFrameTests/InductivePrimitives.lean)), use `public import AppFrame`.
- **Single-field literals**: Prefer angle-bracket notation (`⟨x⟩`, `⟨⟨x⟩⟩`) for single-field primitive/wrapper instances in tests, keeping `{}` only where default-value construction is specifically being tested.
