# Future: SQL Querying, Filtering & CRUD

Ideas for replacing `ExampleInvoicingApp`'s Roslyn source generators (`InsertEndpointGenerator`, `PatchEndpointGenerator`, `QueryEndpointGenerator`, `DbQueryGenerator`) using Lean's type system.

## `Present α` for PATCH Semantics

In `ExampleInvoicingApp`, `Present<T>` distinguishes an omitted JSON field from an explicit `null`:

```lean
inductive Present (α : Type) where
  | missing
  | value (v : α)
  deriving Repr, BEq
```

For nullable columns (`Option T`), `Present (Option T)` cleanly separates:
- `.missing` → do not touch column in `UPDATE`
- `.value none` → `SET col = NULL`
- `.value (some x)` → `SET col = $n`

## Type-Safe Query & Filter AST

Match `[DbQueryOps(...)]` by indexing allowed operators per column:

```lean
inductive QueryOp where
  | eq | neq | any | gt | gte | lt | lte | startsWith | iLike | isNull
```

- Filter expressions (`and`, `or`, `not`, `cmp col op val`) can be validated against a table's allowed `(col, op)` pairs at compile time (dependent types / `Decidable` proof) or at request-decode time.
- Every query automatically injects the tenant predicate (`"TenantId" = $tenantId`) and soft-delete filter (`"DeletedAt" IS NULL` unless explicitly queried) from `TableSchema` roles.

## Parameterized SQL Builder

Build SQL as a pair `(sql : String) × (params : Array SqlValue)` (never string-interpolating user values):
- **`SELECT`**: column list + `WHERE` + `ORDER BY` + `LIMIT`/`OFFSET` + optional `INCLUDE` subqueries.
- **`INSERT ... RETURNING *`**: fills server-generated defaults (`Id`, `CreatedAt`, `UpdatedAt`, `Version`).
- **`UPDATE ... WHERE "TenantId" = $1 AND "Id" = $2 AND "Version" = $3 RETURNING *`**: enforces tenant isolation and optimistic concurrency (`0` rows affected → conflict error).

## Lean Alternative to Roslyn Source Generators

Because Lean has first-class generics, typeclasses, and `Lean.Elab` metaprogramming in the same language:
- Instead of generating `.g.cs` files per entity, we can write generic `insert`, `patch`, and `query` functions parameterized by a `DbModel` typeclass (or `TableSchema` + `FromSqlRow` / `ToSqlParams`).
