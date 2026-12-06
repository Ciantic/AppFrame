# Testing

Tests in `AppFrame` are organized into sibling test libraries — `AppFrameTests/` for the core framework and `ExampleBackend/InvoicingServiceTests/` for the example service — rather than living inside the production `AppFrame/` and `ExampleBackend/InvoicingService/` trees.

This boundary solves three practical problems:

- **Clean production namespaces**: Test-only `public` types (such as sample `public inductive` types used to verify deriving handlers) stay in `AppFrameTests.*` instead of leaking into `AppFrame.*`.
- **Fast `lake build` and removable examples**: Neither test library is marked `@[default_target]` in [lakefile.lean](../lakefile.lean), so `lake build` skips tests. Because `ExampleBackend.InvoicingServiceTests` is a separate executable (`invoicing-service-tests`), deleting `ExampleBackend/InvoicingService` does not break `lake test`.
- **Single-process execution with unit/DB separation**: [AppFrameTests/Main.lean](../AppFrameTests/Main.lean) compiles all core suites into one `@[test_driver]` binary instead of spawning subprocesses. Pure unit suites (`isDb := false`) run without PostgreSQL, while all database integration suites (`isDb := true`) share a single `PgtestServer` instance when run.

## Running Tests

```bash
# Run all core framework tests (unit + PostgreSQL integration)
lake test

# Run only pure / in-process unit tests (skips PgtestServer startup)
lake test -- --unit

# Run only PostgreSQL integration tests
lake test -- --db

# Filter by case-insensitive substring of "<SuiteName>.<caseName>"
lake test -- --unit Zod
lake test -- AppFrame.SQLx

# Run the standalone InvoicingService example tests (supports the same flags)
lake exe invoicing-service-tests
```

## Directory Layout

```text
AppFrameTests/
├── Main.lean                  -- @[test_driver] entry point, CLI args, shared PgtestServer lifecycle
├── Harness.lean               -- TestCase, TestSuite, runSuites, assertTrue/assertEq/assertJsonRoundtrip/assertThrows
├── DbHarness.lean             -- parseRows, expectField, expectCol for SQLx / JSON assertions
├── Primitives.lean            -- AppFrame.Primitives
├── Json.lean                  -- AppFrame.Json
├── Validation.lean            -- AppFrame.Validation
├── Schema.lean                -- AppFrame.Schema (SchemaExpr, SchemaRegistry, JsonSchema AST)
├── SDK/
│   ├── Zod.lean               -- AppFrame.SDK.Zod
│   ├── JsonSchema.lean        -- AppFrame.SDK.JsonSchema
│   └── TypeScript.lean        -- AppFrame.SDK.Spec + AppFrame.SDK.TypeScript
├── InductivePrimitives.lean   -- Inductive deriving DbColumn / Payload (enum + tagged union)
├── Postgres.lean              -- Pure ToSqlValue / FromSqlValue / SqlRow (no DB)
├── FFI/
│   └── RegEx.lean             -- RegEx FFI + Validation.pattern (no DB)
├── State.lean                 -- FromState / WithState (no DB)
├── HTTP.lean                  -- In-process @[http_route] / Route / query & body tests (no DB)
├── SQLx.lean                  -- [db] Pool, transactions, TxNestable savepoints, DI, isolated pools
├── Batching.lean              -- [db] /\$batch validation, forwarding, commits, savepoint rollbacks
└── UserService/
    ├── Models.lean            -- Tenant, User, Role, Membership, UserSession (no DB)
    ├── Permissions.lean       -- Pure/mock Permission, OwnerTenantIds, extractors, attributes (no DB)
    └── PermissionsDb.lean     -- [db] membershipTenantChecker end-to-end against PgtestServer

ExampleBackend/InvoicingServiceTests/
├── Main.lean                  -- Standalone runner reusing AppFrameTests.Harness
├── Primitives.lean            -- Money, TaxRate, IDs
├── Models.lean                -- Models, WithIncludes relations, InvoiceSent cross-field validation
└── Postgres.lean              -- Table schemas and DDL emission
```

`ExampleBackend.InvoicingServiceTests` imports `AppFrameTests.Harness` directly (a one-way dependency, mirroring `ExampleBackend` → `AppFrame`) so both test executables share the same assertions, filtering, and reporting.

## How to Organize and Add New Tests

### Choosing where a test belongs

- **Pure or in-process core tests** go in `AppFrameTests/<Subsystem>.lean` (or under `AppFrameTests/` or `AppFrameTests/UserService/`). If an HTTP or permission feature does not genuinely need PostgreSQL, test it in-process with a minimal mock state struct so it stays in a `--unit` suite.
- **PostgreSQL integration tests** go in a dedicated `*Db.lean` or DB-focused module (`SQLx.lean`, `Batching.lean`, `UserService/PermissionsDb.lean`) with `isDb := true`.
- **Example or application-specific tests** go in a sibling `<Service>Tests/` library with its own `Main.lean` and `lean_exe`, never inside `AppFrameTests/`.

### Adding a unit suite

1. Create a module under `AppFrameTests/` that exports `public def suite : TestSuite`:

```lean
module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.MyFeature

open AppFrameTests.Harness

private def testSomething : IO Unit := do
  assertEq "basic math" (1 + 1) 2

public def suite : TestSuite := {
  name := "AppFrame.MyFeature"
  cases := [
    { name := "something", run := testSomething }
  ]
}

end AppFrameTests.MyFeature
```

2. Import the module and add `AppFrameTests.MyFeature.suite` to `unitSuites` in [AppFrameTests/Main.lean](../AppFrameTests/Main.lean). No `lakefile.lean` changes are needed.

### Adding a DB suite

1. Create a module that exports `public def dbSuite (pool : AppFrame.SQLx.Pool) : TestSuite` with `isDb := true`:

```lean
module

public import AppFrame.SQLx
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.MyFeatureDb

open AppFrameTests.Harness
open AppFrameTests.DbHarness

private def testQuery (pool : AppFrame.SQLx.Pool) : IO Unit := do
  let _ ← pool.execute "CREATE TABLE IF NOT EXISTS my_feature_test (id INT4 PRIMARY KEY)"
  let _ ← pool.execute "DELETE FROM my_feature_test"
  let rows ← pool.query "SELECT 1 AS ok"
  expectCol "query" rows[0]! "ok" (1 : Int32)

public def dbSuite (pool : AppFrame.SQLx.Pool) : TestSuite := {
  name := "AppFrame.MyFeatureDb"
  isDb := true
  cases := [
    { name := "query", run := testQuery pool }
  ]
}

end AppFrameTests.MyFeatureDb
```

2. Import the module and add `AppFrameTests.MyFeatureDb.dbSuite pool` to `dbSuites` in [AppFrameTests/Main.lean](../AppFrameTests/Main.lean).
3. Give each DB suite its own uniquely named tables and initialize/reset them (`CREATE TABLE IF NOT EXISTS ...` + `DELETE FROM ...`) inside the test cases that use them. All DB suites share one `PgtestServer` pool, and any case may be run in isolation via filtering.

## Practical Caveats & Conventions

- **Use `--unit` when iterating without Postgres**: Passing a substring filter without `--unit` (e.g. `lake test -- Zod`) still starts `PgtestServer` because DB test case names could match the filter. Pass `lake test -- --unit Zod` to skip Postgres startup.
- **Empty filter matches fail loudly**: `runSuites` in [AppFrameTests/Harness.lean](../AppFrameTests/Harness.lean) throws an error if zero tests match a filter, so misspelled suite or case names cannot pass silently.
- **`assertThrows` with `throw`**: Because `throw` is polymorphic in its return type, annotate `assertThrows (α := Unit) "label" do ...` when the action body ends in `throw`.
- **Lean `module` visibility**: Every suite module needs `public import AppFrameTests.Harness` (and `public import AppFrame.SQLx` for `dbSuite`) because `TestSuite` and `SQLx.Pool` appear in `public` signatures. If a test module defines `public inductive` types to test deriving handlers (like [InductivePrimitives.lean](../AppFrameTests/InductivePrimitives.lean)), use `public import AppFrame`.
- **Single-field literals**: Prefer angle-bracket notation (`⟨x⟩`, `⟨⟨x⟩⟩`) for single-field primitive/wrapper instances in tests, keeping `{}` only where default-value construction is specifically being tested.
