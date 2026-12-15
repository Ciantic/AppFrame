# Inserting, Batch Validation, and HTTP Insert Routes

`AppFrame.Repository.Insertable` derives typed insert contracts (`M.Insert`) from `DbTable` models, plans parameterized multi-row `INSERT ... SELECT ... FROM unnest(...) RETURNING ...` statements with column-array bind parameters and per-row `DEFAULT` support, classifies PostgreSQL constraint errors (`23505` / `23503`), and optionally builds authenticated `POST` routes via `insertRoute`.

## Why Derive `M.Insert` Instead of Using `M` Directly

A full database model `M` includes server-managed columns such as `version`, `createdAt`, `updatedAt`, and database-generated UUID primary keys. Requiring callers to supply `version := 0` or `createdAt := ...` leaks persistence internals into every API payload and forces hand-written DTOs for every table.

`deriving DbInsertable` derives `M.Insert` directly from the model's `Table` metadata and field types:

- **`Primitives.Version`**: omitted from `M.Insert` and from the `INSERT` column list so PostgreSQL applies `DEFAULT 0` (declared via `@[db_default "0"]`).
- **Non-nullable DB-defaulted columns** (columns whose type or field carries `@[db_default]`—such as `Primitives.UuidV7` / `*Id` primary keys, `Primitives.CreatedAt`, and `Primitives.UpdatedAt`—excluding foreign-key columns from `@[db_relation]` or non-`id` `*Id` fields and fields unset with `@[db_default (field := none)]`): become `AppFrame.Repository.Present T := .absent` on `M.Insert` ([AppFrame/Repository/Present.lean](../AppFrame/Repository/Present.lean)). When omitted (or `null` in JSON), they decode as `.absent` and SQL emits `DEFAULT` in that cell (`uuidv7()` / `now()` / custom SQL); when supplied, `.present v` binds `$N`.
- **Nullable DB-defaulted columns** (`Option T` or `Primitives.DeletedAt` with `@[db_default]`): become `AppFrame.Repository.Present (Option T) := .absent` (`Present DeletedAt := .absent`) on `M.Insert`—the same `Present` wrapper used by `M.Projection` and future `M.Patch`. `.absent` (omitted in JSON) emits SQL `DEFAULT`, `.present none` / `.present {}` (explicit JSON `null`) binds SQL `NULL`, and `.present (some v)` binds `$N`.
- **Plain nullable columns** (`Option T` and `Primitives.DeletedAt` without `@[db_default]`): keep their plain `Option T := none` / `DeletedAt := {}` type; JSON accepts either omission or explicit `null` and SQL binds `NULL`.
- **Non-nullable columns with a Lean default** (such as `total : Int64 := 0` or `tags : List String := []`): keep their non-nullable type and Lean default on `M.Insert`. JSON callers may omit the field (falling back to the Lean default), while explicit `null` is rejected.
- **Required non-nullable columns** (such as non-nullable `tenantId`, non-defaulted or composite primary keys, and required scalars): remain required in both Lean and JSON. Optional owner-tenant columns (`tenantId : Option TenantId`, such as on `UserService.ApiKey`) default to `none` and accept omission or explicit `null`, representing global (unscoped) records that require the global insert permission rather than a tenant-scoped permission.

`deriving DbInsertable` also generates `M.toInsert : M → M.Insert` and a `Coe M M.Insert` instance (dropping `version` and wrapping `Present` fields in `.present`), so a full `M` value can be passed directly to `db.insertOne`, `db.insert`, or `planInsert` when you already have one in hand.

The derived `Schema` for `M.Insert` mirrors those JSON rules one-to-one, so the generated Zod schema accepts exactly what the server accepts: nullable optionals and DB-defaulted columns render as `z.exactOptional(<inner>.nullable())` (omission and `null` are both valid), while non-nullable defaulted columns stay non-nullable. That keeps typed clients able to send `null` for nullable columns and to re-insert a projection without null-stripping, while `null` on a column such as `total : Int64 := 0` is still rejected both by Zod and by the server decoder.

## Deriving Primary Keys (`DbKeys`)

`deriving DbKeys` ([AppFrame/Repository/Keys.lean](../AppFrame/Repository/Keys.lean)) owns the primary-key representation, so insert, patch, merge, and future repository constructs share one nominal key type instead of each inventing its own:

- **`{Model}PK`** (alias `M.PK`) is generated for every model, even when the key is a single column. It holds exactly the primary-key fields in model order and derives `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`, `AppFrame.Schema.Schema`, plus `DecidableEq`/`Hashable` when supported.
- **`{Model}PKV`** (alias `M.PKV`) is generated when the model has a `version` column: the primary-key fields followed by `version`. That is the natural identity-plus-concurrency token for later `patch` / `merge` constructs, so it is derived eagerly rather than re-derived per operation.
- **`{Model}PKT`** (alias `M.PKT`) and **`{Model}PKTV`** (alias `M.PKTV`) are generated for tenant-owned models (`tenantId` / `ownerTenantId` with `PgTenantKey`), appending the owner-tenant column (and `version` when versioned) or aliasing `M.PK` / `M.PKV` when the tenant column is already part of the primary key.
- **`AppFrame.Repository.Keys M`** exposes `pkColumns`, `PK`, the JSON/Schema/Validation instances, `pkDecodeRow` (decode a key from a `RETURNING` row), and `pkExtract?` (read the key of a full model value).
- Models with a `version` column also get **`AppFrame.Repository.Keys.Versioned M`**, and tenant-owned models get **`AppFrame.Repository.Keys.TenantOwned M`** (unversioned) or **`AppFrame.Repository.Keys.TenantVersioned M`** (versioned).

```lean
@[db_primary_key (language, key)]
public structure Translation where
  language : Primitives.LanguageCode
  key : String
  value : String
  deriving DbTable, DbKeys, DbInsertable
```

This generates `TranslationPK { language, key }` with the `Translation.PK` alias; versioned models such as `Invoice` additionally get `InvoicePKV` / `Invoice.PKV`. Because keys are always structures, insert responses and `insertRoute` payloads are JSON objects keyed by column name — a single-`id` key serializes as `[{"id": "..."}]` rather than a bare UUID.

When the primary-key columns do not follow the `id` / `*Id` naming convention, declare them with `@[db_primary_key (...)]` so `DbTable`, `DbKeys`, and `DbInsertable` agree on the key.

## Making a `DbTable` Model Insertable

Opt in with `deriving DbKeys, DbInsertable` alongside `DbTable`:

```lean
public structure Invoice where
  id : InvoiceId
  tenantId : UserService.TenantId
  number : Option String := none
  totalAmount : Money := { amount := 0 }
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbQueryable, DbKeys, DbInsertable
```

`DbInsertable` does not derive keys itself: it requires the `Keys M` instance (it reports a "add `deriving DbKeys`" error otherwise) and sets `Insertable.Key M := M.PK`. `Translation.Insert` keeps both key fields required, `Translation.PK` is `{ language, key }`, and `insert` returns `Array Translation.PK` while `insertReturning` returns full `Translation` rows. See [ExampleBackend/InvoicingService/Models/Translation.lean](../ExampleBackend/InvoicingService/Models/Translation.lean).

## Inserting in Lean (`SQLx` and `InsertPlan`)

Use `db.insert` to insert a batch and return primary keys, `insertOne` for a single record, or `insertReturning` / `insertOneReturning` to decode full `M` rows from `RETURNING`:

```lean
let keys ← db.insert (M := Invoice) #[
  { tenantId := tid, number := some "INV-1", totalAmount := { amount := 100 } },
  { id := some clientId, tenantId := tid, totalAmount := { amount := 200 } }
]
```

To inspect the generated SQL and bound parameters without executing against PostgreSQL, plan first with `planInsert` or `planInsertReturning`:

```lean
let plan ← IO.ofExcept <| (planInsert (M := Invoice) batch).mapError (IO.userError ∘ toString)
IO.println plan
let res ← db.executeInsertPlan plan
```

`executeInsertPlan` runs inside `db.withTxIf`, so a `23505` unique violation (`InsertError.conflict`) or `23503` foreign key violation (`InsertError.foreignKeyViolation`) rolls back the transaction or nested savepoint cleanly and returns `.error` instead of aborting an outer batch transaction.

## Optional HTTP Insert `Route`s

Just like `queryRoute`, `insertRoute` stays decoupled from pure model modules and is called at the service/HTTP layer:

```lean
import AppFrame.Repository.HTTP

open AppFrame.Repository.HTTP (insertRoute)

public def buildRouter : IO (HTTP.Router AppState) :=
  (HTTP.Router.empty : HTTP.Router (State.WithCtx Principal AppState))
    |>.addRoute (insertRoute Invoice "/api/invoices")
    |>.addRoute (insertRoute Customer "/api/customers" (maxBatchSize := 500))
    |>.withMiddleware UserService.Permissions.authenticate
```

`insertRoute` is a plain Lean function that creates a `POST` route accepting `Array M.Insert` and returning `201 Created` with `Array (Insertable.Key M)`. Like `queryRoute`, the state type and instances are resolved from the expected type at the use site, so the same model can be mounted on several routers without clashes.

To give a route a name, bind the result in your own `def`; the signature supplies `S` and the instances:

```lean
public def invoiceInsertRoute {S : Type}
    [State.FromState S SQLx.Db]
    [State.FromState S UserService.Permissions.Principal]
    [UserService.Permissions.TenantPermissionChecker S] :
    HTTP.Route S (State.WithCtx (HTTP.Validated (Array (Insertable.Insert Invoice))) S) :=
  insertRoute Invoice "/api/invoices"
```

The route then provides:

- **Validation & preconditions**: invalid JSON returns `400` (`invalidJson`), field validation failures return `422` (`validationFailed`), and empty batches, oversized batches, or duplicate keys within the request return `400` (`emptyBatch`, `batchTooLarge`, `duplicateKey`).
- **Constraint conflicts**: PostgreSQL `23505` and `23503` errors return `409 Conflict` (`conflict` and `foreignKeyViolation`).
- **Authorization**: dispatched by `InsertAuthorizer S M` from the router's state type `S` (see [Permissions](permissions.md#custom-repository-authorization)). When `AppFrame.UserService.Permissions` is imported and `S` carries `Principal`, `UserService` provides default `(priority := low)` authorization using `{entity}:insert` (for example `invoice:insert`), dispatched via `InsertOwnership M scope` emitted by `deriving DbInsertable`: tenant-scoped models check every `tenantId` present in the batch via `TenantPermissionChecker` (callers with global `{entity}:insert` can insert across tenants), while non-tenant models check global `{entity}:insert`. Use `UserService.Permissions.globalInsertRoute` to force global authorization on a tenant model, `UserService.Permissions.tenantInsertRoute` to require a tenant-scoped model, or `AppFrame.Repository.HTTP.publicInsertRoute` for an unauthenticated route (optionally wrapped with `AppFrame.Repository.authorizeRows`). Pass `(maxBatchSize := ...)`, `(operationId := some "...")`, `(batchable := false)`, `(transactional := false)` to customize.
- **SDK generation**: `RouteMeta` populates `bodySchema`, `outputSchema`, and all `HttpError` variants automatically, so `AppFrame.SDK` emits `{Entity}Insert` (and `{Entity}Key` for composite keys) Zod v4 schemas and typed TypeScript client methods.

## Caveats and Current Scope

- **Batch limits and column-array binding (`InsertLimits`)**: `renderInsert` binds one typed array parameter per active column via `SELECT ... FROM unnest($1::..., ...)`, so the SQL text and parameter count stay `O(columns)` regardless of batch size (avoiding PostgreSQL's 65,535 bind-parameter ceiling on large batches and keeping query shapes stable for plan caching). Columns omitted across the entire batch are dropped from `INSERT (...)` so PostgreSQL applies table defaults natively; columns with mixed present/absent rows bind a `boolean[]` mask alongside the value array and fall back to the column's `@[db_default]` expression per row; array-typed columns (such as `text[]`) are bound as `text[]` of PostgreSQL array literals and cast back per row. `InsertLimits.maxBatchSize` defaults to `1000` to bound payload and transaction size.
- **Non-dependent Lean defaults**: non-nullable fields on `M` with a zero-argument default expression become optional in `M.Insert` JSON; fields whose default expression depends on earlier fields remain required.
- **Partial `RETURNING` projections**: `planInsert` returns primary keys (`Insertable.Key M`) and `planInsertReturning` returns full `M` rows; custom DTO `RETURNING` projections are not part of `Insertable`.
