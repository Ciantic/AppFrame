# AppFrame Documentation

`AppFrame` is a Lean 4 (`leanprover/lean4:v4.36.0`) domain and application-framework prototype modeled after `ExampleInvoicingApp`.

Documentation uses canonical declaration names. Application code can abbreviate
them with `open AppFrame` and, for runner APIs, `open AppFrame.Runner`.

## Contents

- [Project Layout](project-layout.md) — Single root Lake package structure, module-to-path rules, and targets.
- [Models and Primitives](models-and-primitives.md) — Inventory of `AppFrame.Common`, `AppFrame.UserService`, and `InvoicingService` types and current simplifications.
- [Deriving and JSON](deriving-and-json.md) — `AppFrame.Common.Primitive`, `AppFrame.Common.Model`, transparent JSON derivers, and scalar JSON instances.
- [Validation](validation.md) — `AppFrame.Common.Validation`, applicative error accumulation, `Validatable` / `ValidateFields` deriving, and cross-field rules.
- [PostgreSQL Schema & Table Deriving](postgres.md) — `AppFrame.Postgres.PgType`, `PgTypes`, `Column`, `TableSchema`, tenant-scoped keys, and `deriving AppFrame.Postgres.Table`.
- [Relations and Navigation](relations.md) — `AppFrame.Common.Relation`, `WithIncludes`, current relation placement, and open design options.
- [Runner & SQLx](runner.md) — `AppFrame.Runner.State` (`FromState`, `WithState`, `deriving AppFrame.Runner.State.FromState`, `deriving AppFrame.Runner.SQLx.WithTxNestable`), `AppFrame.Runner.HTTPServer` (`Server S`, `FromRequest`, route attributes), `AppFrame.Runner.SQLx` (`Pool`, `TxNestable`, `SqlParam`), `AppFrame.Runner.PgtestServer`, and `runner_ffi`.
- [Permissions](permissions.md) — `AppFrame.UserService.Permissions` (`Principal`, `Authenticator`, `OwnerTenantIds` / `OwnerTenantSet`, `TenantPermissionChecker`, optional endpoint extractors, route combinators, and `membershipTenantChecker`).
- [Migrating to Modules](migrate-to-modules.md) — Step-by-step plan and checklist for adopting Lean 4's `module` system (`public import`, `meta import`, `public`/`private` defaults, and `AppFrame`-specific deriving/macro notes).

## Future Design Notes

- [SQL Schema & DDL](future/sql-schema.md) — Declarative `TableSchema`, PostgreSQL DDL emission, triggers, and replacing C# attributes.
- [SQL Query & CRUD](future/sql-query-and-crud.md) — `Present α` for PATCH, type-safe filter AST, and parameterized SQL builders.
- [Navigations & Includes](future/navigations-and-includes.md) — Join metadata, nested `IncludeTree`, ergonomic accessors, and cyclic relation placement.
- [Codegen, Auth, Batching & Primitives](future/codegen-and-runtime.md) — TypeScript/Zod emitter, tenant permissions, batching, and fixed-point primitives.

## Common Commands

```bash
# Build all libraries and TestBackend
lake build

# Run all test suites (common-tests, invoicing-service-tests, user-service-tests)
lake test

# Run the TestBackend executable
./run.sh
```
