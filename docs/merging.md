# Merging (Full-Record Upsert), Optimistic Concurrency, and HTTP Put Routes

`DbMergeable` derives a typed `M.Merge` payload for a full-record upsert. PostgreSQL uses `MERGE ... RETURNING merge_action()`. SQLite can use an update followed by a conditional insert. Both tell callers which action succeeded for each item. See [why each dialect builds its own SQL](database-design.md).

## Why Full-Record `MERGE` (`PUT` Semantics)

`Insertable` (`POST`) only inserts new rows and `Patchable` (`PATCH`) only updates existing rows. When a caller or sync job has a batch of desired records — such as natural-key lookup tables (`Translation`), external imports, or client-generated `UuidV7` records mixing new and existing items — `Mergeable` lets you upsert the whole batch in one atomic PostgreSQL `MERGE` statement without querying first or splitting the payload.

`M.Merge` uses **full-record (`PUT`) semantics** rather than `Patchable`'s partial `Present` fields. That avoids the contradiction where `INSERT` needs non-defaulted `NOT NULL` columns while `UPDATE` would allow omitting them:

- **Primary keys** (`id`, `*Id`, or `@[db_primary_key]`): required `T` on `M.Merge`, matched in `ON`. Every record in a merge batch has a known key.
- **Write guards** (`@[db_write_guard (...)]`): required `T` on `M.Merge` (or `Option T := none` for nullable write-guard columns such as `UserService.ApiKey.tenantId`). When not part of the primary key, each write guard is checked inside `WHEN MATCHED AND _t."col" = _v."wg_i"` (or `IS NOT DISTINCT FROM` when the batch includes `NULL`) rather than in `ON` — so if Tenant A submits a primary key belonging to Tenant B or a global (`NULL`) row, the row matches `ON` (preventing a fall-through `INSERT`), skips `UPDATE`, is absent from `RETURNING`, and rolls back as `notFound` without leaking whether the key exists elsewhere. Any row with a `none` guard value falls back to the global merge permission.
- **`Primitives.Version`**: `Option Primitives.Version := none` on `M.Merge`:
  - `none` (omitted or `null` in JSON) means **insert-only**: `WHEN NOT MATCHED AND _v."ver" IS NULL THEN INSERT`. If a row with that key already exists in the same tenant, neither branch fires and the batch rolls back with `MergeError.versionConflict`.
  - `some v` means **update-only**: `WHEN MATCHED AND _v."ver" IS NOT NULL AND _t."version" = _v."ver" THEN UPDATE` (incrementing `"version" = _t."version" + 1`). If the row was deleted (`notFound`) or has a different version (`versionConflict`), the batch rolls back instead of silently resurrecting or overwriting.
  - Unversioned models (such as `Translation`) omit the version guard and perform unconditional insert-or-update.
- **`Primitives.CreatedAt`**: `Present CreatedAt := .absent`. Used on `INSERT` (defaulting to SQL `DEFAULT` when `.absent`), and **never overwritten** on `UPDATE`.
- **`Primitives.UpdatedAt`**: `Present UpdatedAt := .absent`. Uses SQL `DEFAULT` on `INSERT` when `.absent`, and auto-bumps to `now()` (or its `@[db_default]`) on `UPDATE` when `.absent`.
- **Other DB-defaulted columns**: `Present T := .absent`. Omitted on `INSERT` to apply the table default, and left untouched on `UPDATE` when `.absent`.
- **Nullable columns without DB default** (`Option T`, `Primitives.DeletedAt`): default to `none` / `{}`. Omitting them in `PUT` inserts `NULL` and clears existing values to `NULL`.
- **Other non-nullable columns**: required `T` (or defaulted to their Lean default value if the model defines one); written on both `INSERT` and `UPDATE`.

`deriving DbMergeable` ([AppFrame/Repository/Mergeable/Deriving.lean](../AppFrame/Repository/Mergeable/Deriving.lean)) also generates `M.toMerge : M → M.Merge` (and `Coe M M.Merge`), which copies all fields from an existing `M`, wraps `version` in `some m.version`, and wraps `Present` fields in `.present`:

```lean
let outcome ← db.mergeOneReturning (M := Invoice) {
  existingInvoice.toMerge with
  notes := some "Updated via PUT"
  updatedAt := .absent
}
```

## Return Values (`MergeOutcome` and `MergeAction`)

PostgreSQL 17+ supports `RETURNING merge_action(), ...`, so every `Mergeable` execution returns `MergeOutcome α` (`{ action : MergeAction, value : α }`) in input order, where `MergeAction` is `.inserted` (`"inserted"`) or `.updated` (`"updated"`):

- `db.merge` / `db.mergeOne` returns `MergeOutcome (Mergeable.Result M)` — `M.PKV` (with the new incremented `version`) for versioned models, or `M.PK` for unversioned models.
- `db.mergeReturning` / `db.mergeOneReturning` returns `MergeOutcome M` with full decoded rows.

```lean
let outcomes ← db.merge (M := Translation) #[
  { language := ⟨"en"⟩, key := "hello", value := "Hello!" },
  { language := ⟨"sv"⟩, key := "hello", value := "Hej" }
]
-- outcomes[0].action == .updated, outcomes[1].action == .inserted
```

To inspect generated SQL before executing, call `planMerge` or `planMergeReturning`:

```lean
let plan ← IO.ofExcept <| (AppFrame.Planning.planMerge (M := Translation) (target := db.target) batch).mapError (IO.userError ∘ toString)
IO.println plan
let res ← db.executeMergePlan plan
```

All execution runs inside `db.withTxIf`:

- If any row in the batch fails to match a `WHEN` branch, the whole batch rolls back. For versioned models, a diagnostic `SELECT` on `(PK, tenantId?)` distinguishes **`MergeError.versionConflict`** from **`MergeError.notFound`**.
- PostgreSQL `23505` (unique violation) maps to `MergeError.conflict` and `23503` (foreign key violation) maps to `MergeError.foreignKeyViolation`.

## Optional HTTP Put `Route`s

Just like `insertRoute` and `patchRoute`, `mergeRoute` stays decoupled from model modules and is mounted on the HTTP router ([ExampleBackend/Router.lean](../ExampleBackend/Router.lean)):

```lean
import AppFrame.Repository.Api

open AppFrame.Repository.Api (mergeRoute)

public def buildRouter : IO (Api.Router AppState) := do
  let r : Api.Router (State.WithCtx UserService.Permissions.Principal AppState) := Api.Router.empty
  let r ← r.addRouteE (mergeRoute Invoice "/api/invoices" (database := .service InvoicingService.Schema))
  let r ← r.addRouteE (mergeRoute Translation "/api/translations" (database := .service InvoicingService.Schema))
  return r.withMiddleware UserService.Permissions.authenticate
```

`mergeRoute` creates a `PUT` route accepting `Array M.Merge` and returning `200 OK` with `Array (MergeOutcome (Mergeable.Result M))`:

- **Validation & preconditions**: invalid JSON returns `400` (`invalidJson`), field validation failures return `422` (`validationFailed`), and empty batches, oversized batches, or duplicate keys return `400` (`emptyBatch`, `batchTooLarge`, `duplicateKey`).
- **Missing rows & conflicts**: missing rows and cross-tenant key collisions return `404` (`notFound`), while stale versions / existing rows submitted without `version` (`versionConflict`), unique violations (`conflict`), and foreign key violations (`foreignKeyViolation`) return `409 Conflict`.
- **Authorization**: dispatched by `MergeAuthorizer S M` from the router's state type `S` (see [Permissions](permissions.md#custom-repository-authorization)). When `AppFrame.UserService.Permissions` is imported and `S` carries `Principal`, `UserService` provides default `(priority := low)` authorization using `{entity}:merge` (for example `invoice:merge`), dispatched via `MergeOwnership M scope` emitted by `deriving DbMergeable`. Use `UserService.Permissions.globalMergeRoute`, `UserService.Permissions.tenantMergeRoute`, or `AppFrame.Repository.Api.publicMergeRoute` for explicit auth control.
- **SDK generation**: `RouteMeta` populates `bodySchema` (`Array {Entity}Merge`), `outputSchema` (`Array (MergeOutcome {Entity}PKV)` or `Array (MergeOutcome {Entity}PK)`), and all `ApiError` variants automatically.

## Caveats and Current Scope

- **PostgreSQL 17+ required**: `MERGE ... RETURNING merge_action()` requires PostgreSQL 17 or newer (the project's test harness runs PostgreSQL 18).
- **Concurrent inserts of the same new key**: unlike `INSERT ... ON CONFLICT`, PostgreSQL `MERGE` does not prevent `23505` unique violations if two concurrent transactions `MERGE` the same brand-new primary key simultaneously. `Mergeable` maps `23505` to `MergeError.conflict` (`409 Conflict`) and rolls back cleanly.
- **No `WHEN NOT MATCHED BY SOURCE THEN DELETE`**: `Mergeable` currently models full-record upsert only; scoped collection reconciliation (deleting target rows absent from the batch under a parent scope) is intentionally deferred.
- **Batch limits and column-array binding (`MergeLimits`)**: the PostgreSQL compiler binds one typed array parameter per active column via `USING unnest($1::..., ...)`, so the SQL text and parameter count stay `O(columns)` regardless of batch size (avoiding PostgreSQL's 65,535 bind-parameter ceiling on large batches and keeping query shapes stable for plan caching). Array-typed columns (such as `text[]`) are bound as `text[]` of PostgreSQL array literals and cast back per row so ragged lengths and `NULL` elements work cleanly. `MergeLimits.maxBatchSize` defaults to `1000` to bound payload and transaction size.
