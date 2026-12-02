# Future: SQL Querying, Filtering & CRUD

> [!NOTE]
> This note outlines unimplemented design ideas for type-safe SQL querying and CRUD builders on top of `AppFrame.Postgres.TableSchema` and `AppFrame.Runner.SQLx`.

## Why Build a Typed Query Layer

Today, handlers write parameterized SQL strings directly against `SQLx.Pool` or `SQLx.TxNestable` using `SqlParam`. A typed query layer parameterized by `AppFrame.Postgres.TableSchema` can eliminate repetitive boilerplate—and enforce tenant isolation and optimistic concurrency by construction—without code-generation steps.

## `Present α` for PATCH Semantics

For partial updates, a three-state `Present α` distinguishes an omitted JSON field from an explicit `null`:

```lean
inductive Present (α : Type) where
  | missing
  | value (v : α)
  deriving Repr, BEq
```

For nullable columns (`Option T`), `Present (Option T)` separates `.missing` (leave column untouched), `.value none` (`SET col = NULL`), and `.value (some x)` (`SET col = $n`).

## Type-Safe Filter AST and Tenant Isolation

A filter AST (`and`, `or`, `not`, `cmp col op val`) can be checked against a table's `TableSchema` columns and allowed operators at compile time or request-decode time. Because `TableSchema` already records `ownerTenantColumn` (and can mark soft-delete columns), generated `SELECT`, `UPDATE`, and `DELETE` builders can automatically inject:

- Tenant predicates (`"tenantId" = $tenantId`)
- Optimistic concurrency checks (`"version" = $version`, treating `0` affected rows as a conflict)
- Parameterized `SqlParam` bindings (`(sql : String) × Array SqlParam`), never string-interpolating user values
