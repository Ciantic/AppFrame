# Patching, Optimistic Concurrency, and HTTP Patch Routes

`DbPatchable` derives a typed `M.Patch` payload that keeps identity, version checks and optional changes separate. PostgreSQL can update a whole batch using `UPDATE ... FROM unnest(...)`. SQLite builds individual updates. A stale version rolls back the batch on either database. See [why each dialect builds its own SQL](database-design.md).

## Why Derive `M.Patch` With Required Identity + `Present` Fields

Partial updates need to distinguish three states for every mutable column:

1. **Omitted** (`.absent`): leave the column untouched in PostgreSQL (or auto-bump `updatedAt = now()`).
2. **Explicit `null`** (`.present none` / `.present {}` on nullable columns): clear the column to SQL `NULL`.
3. **Supplied value** (`.present v`): update the column to `$N`.

At the same time, a patch cannot safely omit *who* is being updated or *which version* the caller last read. `deriving DbPatchable` ([AppFrame/Repository/Patchable/Deriving.lean](../AppFrame/Repository/Patchable/Deriving.lean)) therefore keeps identity and concurrency fields required while wrapping all other columns in `AppFrame.Repository.Present` ([AppFrame/Repository/Present.lean](../AppFrame/Repository/Present.lean)):

- **Primary keys** (`id`, `*Id`, or `@[db_primary_key]`): required `T` on `M.Patch`, matched in `WHERE`.
- **Write guards** (`@[db_write_guard (...)]`): separate (non-PK) write-guard columns become optional `Option T := none` fields on `M.Patch` (and are never patchable). When supplied (`some v`), they are matched in `WHERE` (or `(_v."wg_i" IS NULL OR _t."col" = _v."wg_i")` in mixed multi-row batches) so a caller authorized for Tenant A cannot mutate a row belonging to Tenant B by supplying its `id` alongside Tenant A's `tenantId`. When omitted (`none`), no `WHERE` predicate is added for that column and authorization falls back to the global permission. Write guards that are already part of the primary key remain required PK fields.
- **`Primitives.Version`**: required `Primitives.Version` with **no** default on `M.Patch`. SQL checks `WHERE "version" = $N` and sets `"version" = "version" + 1`. Unversioned models (such as `Translation`) simply omit this check.
- **`Primitives.UpdatedAt`**: `Present UpdatedAt := .absent`. When `.absent`, SQL automatically sets `"updatedAt" = now()` (or its `@[db_default]` expression); when `.present ts`, SQL binds the explicit timestamp.
- **Other non-nullable columns** (including `CreatedAt` and columns with Lean defaults): `Present T := .absent`. Omission leaves the column unchanged; explicit JSON `null` is rejected.
- **Nullable columns** (`Option T`, `Primitives.DeletedAt`): `Present (Option T) := .absent` / `Present DeletedAt := .absent`. Omission leaves the column unchanged; explicit JSON `null` clears it to SQL `NULL`.

`deriving DbPatchable` also generates `M.emptyPatch : M → M.Patch`, which copies the required identity/tenant/version fields from an existing `M` and sets every patchable field to `.absent`:

```lean
let updated ← db.patchOneReturning (M := Invoice) {
  existingInvoice.emptyPatch with
  number := .present (some "INV-2026-001")
}
```

## Return Values (`M.PKV` vs `M.PK`)

`Patchable` reuses the nominal key types from `deriving DbKeys` ([AppFrame/Repository/Keys.lean](../AppFrame/Repository/Keys.lean)):

- **Versioned models**: `Patchable.Result M := M.PKV` — returns the primary key plus the **new** incremented `version`, so callers can chain subsequent patches without re-querying.
- **Unversioned models**: `Patchable.Result M := M.PK` — returns the primary key.

## Patching in Lean (`AppFrame.Db` and `PatchPlan`)

Use `db.patch` / `db.patchOne` to update rows and return `M.PKV` / `M.PK`, or `db.patchReturning` / `db.patchOneReturning` to decode full `M` rows from `RETURNING`:

```lean
let results ← db.patch (M := Invoice) #[
  { invoice1.emptyPatch with totalAmount := .present { amount := 1500 } },
  { invoice2.emptyPatch with notes := .present none }
]
```

Single-row patches emit a direct `UPDATE ... SET ... WHERE ... RETURNING ...`. Multi-row patches emit a single set-based `UPDATE ... AS _t SET ... FROM unnest(...) AS _v(...)` binding one typed column array per active column, with `boolean[]` presence masks and `CASE WHEN` expressions only for columns that are `.present` in some rows and `.absent` in others, and reorder `RETURNING` rows back to match the input batch order.

All execution runs inside `db.withTxIf`:

- If any row in the batch fails to match, the whole batch rolls back. For versioned models, a lightweight diagnostic `SELECT` on `(PK, tenantId?)` distinguishes **`PatchError.versionConflict`** (the row exists with a different `version`) from **`PatchError.notFound`** (no matching row or mismatched `tenantId`).
- PostgreSQL `23505` (unique violation) maps to `PatchError.conflict` and `23503` (foreign key violation) maps to `PatchError.foreignKeyViolation`, rolling back the transaction or nested savepoint cleanly.

To inspect generated SQL before executing, call `planPatch` or `planPatchReturning`:

```lean
let plan ← IO.ofExcept <| (AppFrame.Planning.planPatch (M := Invoice) (target := db.target) batch).mapError (IO.userError ∘ toString)
IO.println plan
let res ← db.executePatchPlan plan
```

## Optional HTTP Patch `Route`s

Just like `queryRoute` and `insertRoute`, `patchRoute` stays decoupled from model modules and is mounted on the HTTP router:

```lean
import AppFrame.Repository.Api

open AppFrame.Repository.Api (patchRoute)

public def buildRouter : IO (Api.Router AppState) := do
  let r : Api.Router (State.WithCtx UserService.Permissions.Principal AppState) := Api.Router.empty
  let r ← r.addRouteE (patchRoute Invoice "/api/invoices" (database := .service InvoicingService.schema))
  let r ← r.addRouteE (patchRoute Customer "/api/customers" (database := .service InvoicingService.schema) (maxBatchSize := 500))
  return r.withMiddleware UserService.Permissions.authenticate
```

`patchRoute` creates a `PATCH` route accepting `Array M.Patch` and returning `200 OK` with `Array (Patchable.Result M)`:

- **Validation & preconditions**: invalid JSON returns `400` (`invalidJson`), field validation failures return `422` (`validationFailed`), and empty batches, oversized batches, duplicate keys, or records with zero `.present` fields return `400` (`emptyBatch`, `batchTooLarge`, `duplicateKey`, `emptyPatch`).
- **Missing rows & conflicts**: missing rows return `404` (`notFound`), while stale versions, unique violations (`23505`), and foreign key violations (`23503`) return `409 Conflict` (`versionConflict`, `conflict`, `foreignKeyViolation`).
- **Authorization**: dispatched by `PatchAuthorizer S M` from the router's state type `S` (see [Permissions](permissions.md#custom-repository-authorization)). When `AppFrame.UserService.Permissions` is imported and `S` carries `Principal`, `UserService` provides default `(priority := low)` authorization using `{entity}:patch` (for example `invoice:patch`), dispatched via `PatchOwnership M scope` emitted by `deriving DbPatchable`. Use `UserService.Permissions.globalPatchRoute`, `UserService.Permissions.tenantPatchRoute`, or `AppFrame.Repository.Api.publicPatchRoute` for explicit auth control.
- **SDK generation**: `RouteMeta` populates `bodySchema` (`Array {Entity}Patch`), `outputSchema` (`Array {Entity}PKV` or `Array {Entity}PK`), and all `ApiError` variants automatically.

## Caveats and Current Scope

- **Non-empty patches**: each record in a `Patch` batch must have at least one `.present` patchable column (`emptyPatch` otherwise), avoiding no-op version bumps.
- **Batch limits and column-array binding (`PatchLimits`)**: the PostgreSQL batch compiler binds one typed array parameter per active column via `FROM unnest($1::..., ...)`, keeping SQL text and parameter count `O(columns)` regardless of batch size (avoiding PostgreSQL's 65,535 bind-parameter ceiling on large batches). Array-typed columns (such as `text[]`) are bound as `text[]` of PostgreSQL array literals and cast back per row. `PatchLimits.maxBatchSize` defaults to `1000` to bound payload and transaction size.
- **Immutable identity**: primary keys, `tenantId`, and `version` are required key/concurrency fields on `M.Patch` and are not themselves patchable.
