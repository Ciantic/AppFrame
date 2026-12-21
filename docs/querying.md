# Querying, Wire Format, and Split-Query Includes

`DbQueryable` gives Lean callers and JSON clients a shared vocabulary for filters, ordering and includes. The chosen dialect compiles the query and its child templates. The repository decodes results and assembles the requested projections. See [why each dialect builds its own SQL](database-design.md).

## Why One Shared Query AST

Without a shared query layer, every endpoint or repository method either hand-writes SQL strings or builds ad-hoc filter structs that drift from the wire format. `AppFrame.Repository.Queryable` converges both faces onto a single representation:

1. **In Lean (`M.cols` + `Query M`)**: column handles carry their Lean value type, allowed operators, and sortability at the type level, so invalid filters or unsortable `orderBy` columns fail to compile via `by decide`.
2. **Over JSON (`Query.fromJson?` / `Query.toJson`)**: external requests decode into the exact same `RawQuery` AST, checked against the model's `Queryable` metadata and `QueryLimits`, and serialize back losslessly.
3. **In SQL**, the dialect quotes identifiers and assigns placeholders to bound values. PostgreSQL uses `$1, $2, ...` and SQLite uses `?`.

## Making a `DbTable` Model Queryable

Opt in per model with `@[db_order ...]`, `@[db_query_ops ...]`, and `deriving DbQueryable`:

```lean
@[db_order (number, totalAmount, createdAt),
  db_query_ops {
    id : (eq, any),
    tenantId : (eq),
    number : (eq, startsWith, iLike, isNull),
    totalAmount : (eq, gt, gte, lt, lte, between),
    deletedAt : (isNull)
  }]
public structure Invoice where
  id : InvoiceId
  tenantId : UserService.TenantId
  number : Option String := none
  totalAmount : Money := { amount := 0 }
  createdAt : Primitives.CreatedAt
  deletedAt : Primitives.DeletedAt := {}
  deriving DbTable, DbQueryable
```

When fields allow the same filters, list them together. For example, the [invoice model](../ExampleBackend/InvoicingService/Models/Invoice.lean) uses `issueDate, dueDate : (eq, gte, lte, between, isNull)` to give both dates the same operators. Each field can appear only once.

`deriving DbQueryable` validates every operator against the column's PostgreSQL type and nullability at compile time (for example, `iLike` and `startsWith` require `.text`, `isNull` requires a nullable column, and `overlaps`/`containsAll` require an array column) and generates:

- `Invoice.Field` and `Invoice.OrderField` enums
- `Invoice.cols` (typed `ColRef` handles) and `Invoice.query`
- `Invoice.Projection` (where every scalar field is wrapped in `Present α`, distinguishing `.absent` from `.present none`)
- `Invoice.fromSqlRow`, `Invoice.decodeProjection`, and the `Queryable Invoice` instance

## Building Queries in Lean

Use `M.cols` to construct type-checked filters and `OrderTerm`s, then run `db.queryModels` for full rows or `db.queryProjections` for partial `select` and `include`:

```lean
let c := Invoice.cols
let q :=
  Invoice.query
    |>.select [.id, .number, .totalAmount]
    |>.filters [
      c.deletedAt.isNull,
      c.number.startsWith "INV-",
      Filter.or [
        c.totalAmount.between { amount := 100 } { amount := 500 },
        c.number.iLike "%2026%"
      ]
    ]
    |>.orderBy [c.totalAmount.desc]
    |>.limit 20
    |>.offset 0

let projs ← db.queryProjections q graph
```

Unselected columns stay `Present.absent` (omitted from `Lean.toJson`), while selected columns whose SQL value is `NULL` decode as `Present.present none` (serialized as explicit `null`).

### Planning vs. Executing Queries

When you want to inspect or print the rendered SQL and bound parameters before hitting PostgreSQL (or validate and inspect a query without executing it at all), plan the query first into a typed `QueryPlan α` and execute it later:

```lean
let plan ← IO.ofExcept <| (q.planProjections (target := db.target) (graph := graph)).mapError (IO.userError ∘ toString)
IO.println plan -- prints root SQL, params, and all planned split-query include SQLs
let projs ← db.executePlan plan
```

All three execution modes have matching pure planning functions (`q.planModels`, `q.planProjections`, `q.planInto Dto`) returning `Except Sql.PlanError (QueryPlan α)`, which can be executed on a `Db` (pool-backed or transactional) via `executePlan`. `QueryPlan` exposes `plan.sql`, `plan.params`, `plan.includes` (each carrying its rendered `sqlTemplate` and `previewParams : Array (Option SqlValue)`, with `none` for unbound parent join-key params and `some v` for known filter/limit/offset params), `plan.allSql`, and a `ToString` instance. The `queryModels`, `queryProjections`, and `queryInto` methods remain as one-step shorthands.

## JSON Wire Format (`Query ↔ JSON`)

The wire format uses `camelCase` field and operator names:

```json
{
  "select": ["id", "number", "totalAmount"],
  "include": {
    "customer": { "select": ["id", "name"] },
    "rows": {
      "select": ["id", "description", "totalAmount"],
      "filters": { "totalAmount__gte": "100.00" },
      "orderBy": ["totalAmount desc"],
      "limit": 10,
      "offset": 0
    }
  },
  "filters": {
    "deletedAt": null,
    "number__startsWith": "INV-",
    "or": [
      { "totalAmount__between": ["100.00", "500.00"] },
      { "number__iLike": "%2026%" }
    ]
  },
  "orderBy": ["totalAmount desc", "number asc"],
  "limit": 20,
  "offset": 40
}
```

Key rules:
- Bare `"field": value` means `eq`; bare `"field": null` means `isNull: true`.
- Other operators use `field__op` (`neq`, `any`, `notAny`, `gt`, `gte`, `lt`, `lte`, `between`, `contains`, `startsWith`, `endsWith`, `like`, `iLike`, `isNull`, `overlaps`, `containsAll`).
- Keys in a filter object are implicitly `AND`-ed; `"and": [...]` and `"or": [...]` express nested boolean logic. When serializing an `And` group whose children would collide on a JSON key (such as two `or` branches), `Query.toJson` automatically falls back to `{"and": [...]}` so round-tripping is lossless.
- `decodeQueryWireParam` decodes `?q=` strings: empty → `{}`, `{...}` → JSON, otherwise Base64Url/Base64 UTF-8 JSON.

## Relations and Split-Query `include`s

Because Lean forbids circular module imports, `Customer.lean` cannot import `Invoice.lean`. Instead, `Relation` definitions carry `joinColumns : List (String × String)` (pairing `(localCol, targetCol)`), and a service-level `QueryGraph` wires `Queryable` models and their includable `Relation`s together in one place:

```lean
let graph ← do
  let g := QueryGraph.empty
  let g ← g.addRelation Invoice.customerRel
  g.addRelation Invoice.rowsRel
```

To use `Lean.fromJson?` (and generic JSON/HTTP extractors) on `Query M` with `include` clauses, `M` needs a `HasQueryGraph M` instance. Rather than building and registering the `QueryGraph` by hand, you can mark includable relations with `@[db_relation]` and derive `HasQueryGraph` at the service root where all models are imported:

```lean
deriving instance Repository.Queryable.HasQueryGraph for Invoice, Customer
```

`deriving instance Repository.Queryable.HasQueryGraph` walks all reachable `@[db_relation]` edges (from `AppFrame.Relations`) at compile time, using their already-validated `includable` and `joinColumns` metadata, and emits `HasQueryGraph`. Endpoints that want a narrower per-route relation allowlist can still pass a custom graph explicitly to `Query.fromJson? json customGraph`.

When executing `queryProjections`, `AppFrame.Repository.Queryable.Db` uses **batched split queries** rather than SQL `JOIN`s:
- It internally selects any parent `joinColumns` needed by active `include`s (keeping them `.absent` in the final `Projection` if not requested in `select`).
- For each active `include` branch, it collects the distinct non-null parent join keys and asks the dialect for the child statements. PostgreSQL can bind arrays of keys. SQLite chunks the keys to fit its bind budget. Lean attaches the decoded children to their parents.
- When a `.many` include specifies `limit` or `offset`, the child query uses `ROW_NUMBER() OVER (PARTITION BY ...)` so paging applies **per parent** rather than globally.

## Optional HTTP Query `Route`s

Not every `DbQueryable` model should be exposed over HTTP, and pure model modules stay decoupled from `AppFrame.Api`, `AppFrame.HTTP`, `AppFrame.SQLx`, and authorization policies. When you want a `GET <path>?q=...` route for a model, call `queryRoute` at the service/API layer (after `deriving instance Repository.Queryable.HasQueryGraph` if the model has includable relations) using `AppFrame.Repository.Api` (or `AppFrame.Repository.Queryable.Api`):

```lean
import AppFrame.Repository.Api

open AppFrame.Repository.Api (queryRoute)

public def buildRouter : IO (Api.Router AppState) := do
  let r : Api.Router (State.WithCtx UserService.Permissions.Principal AppState) := Api.Router.empty
  let r ← r.addRouteE (queryRoute Invoice "/api/invoices" (database := .service InvoicingService.schema))
  let r ← r.addRouteE (queryRoute Customer "/api/customers" (database := .service InvoicingService.schema) (defaultLimit := 25) (maxLimit := 100))
  return r.withMiddleware UserService.Permissions.authenticate
```

`queryRoute` is a plain Lean function, not a macro. The route's state type `S` and the instances it needs are resolved from the expected type at the use site, so it composes straight into a router pipeline and the same model can be exposed on several routers — or twice in the same one — without clashes.

`queryRoute` checks at compile time that the model implements `Queryable`, that literal `path`s start with `/` and literal `defaultLimit`/`maxLimit` bounds satisfy `1 ≤ defaultLimit ≤ maxLimit` (via `by decide`), and that write-guarded models emit `WriteGuardsFilterable` (meaning every write-guard column allows `eq` or `any`).

When you *do* want a reusable named route, bind the result in your own `def`: the signature supplies `S` and the instances, and `queryRoute` resolves against that expected type.

```lean
public def invoiceQueryRoute {S : Type}
    [State.FromState S UserService.Permissions.Principal]
    [UserService.Permissions.ScopedPermissionChecker S] (database : RouteDatabase S) :
    Except Sql.PlanError (Api.Route S (State.WithCtx (Api.Validated (Query Invoice)) S)) :=
  queryRoute Invoice "/api/invoices" (database := database)

-- Inside buildRouter, with an authenticated router r
let r ← r.addRouteE (invoiceQueryRoute (.service InvoicingService.schema))
```

The [database binding](service-databases.md) supplies the dialect and session. The default policy uses `[FromState S Principal]` for authentication and `[ScopedPermissionChecker S]` for write-guarded models.

### Authorization Defaults and Explicit Modes

Authentication and permissions are dispatched by `QueryAuthorizer S M` based on the router's state type `S` (see [Permissions](permissions.md#custom-repository-authorization)). When `AppFrame.UserService.Permissions` is imported and `S` carries `Principal`, `UserService` provides default `(priority := low)` authorization using `{entity}:query` (e.g. `invoice:query`, `invoicerow:query`), using the write guards emitted by `deriving DbQueryable`.

- **Write-guarded models** require a principal and a scoped checker. Unless all required permissions are global, constrain every guard with top-level `eq` or `any` filters. `Query.filterValues` rejects a guard under `or` even when another condition constrains the same column at the top level. For a composite guard, the policy checks every combination of tenant and user.
- **Includes** inherit the root scope only if each edge joins every guard to the same guard on the target and both models have the same guards. For example, a tenant-scoped invoice can include its rows through `[("tenantId", "tenantId"), ("id", "invoiceId")]`. Joining on invoice ID alone requires global permission for the rows and all their descendants. Custom authorizers on separate target routes do not run during includes.
- **Unguarded models** (`WriteGuards M []`) require `[FromState S Principal]` only (no `ScopedPermissionChecker S` needed) and check global `{entity}:query` plus `{target}:query` for every active `include`.
- **Explicit modes and opt-out**:
  - `globalQueryRoute` (`AppFrame.UserService.Permissions`) forces global `{entity}:query` authorization even on a tenant-scoped model (only `[FromState S Principal]` is required).
  - `tenantQueryRoute` (`AppFrame.UserService.Permissions`) explicitly requires `WriteGuards M ["tenantId"]` and `WriteGuardsFilterable M`.
  - `publicQueryRoute` (`AppFrame.Repository.Api`) creates an unauthenticated route (takes the same `RouteDatabase S`), which you can also wrap with `AppFrame.Repository.authorizeQuery` for a one-off closure.
- **Options**: pass `(operationId := some "...")` / `(graph := some customGraph)` / `(batchable := false)` / `(transactional := false)` to customize route metadata, or use `globalQueryRoute` / `tenantQueryRoute` with `(permission := some (Permission.of "billing" "query"))` to override the root permission.
- **Model-level override**: `@[db_query_permission billing:query]` on the structure replaces `{entity}:query` for that model everywhere — its own route *and* every `include` relation that targets it. You can combine multiple permissions with `and` (or repeated `@[db_query_permission ...]` attributes) when a summary or join model spans multiple domains, since a route-level `(permission := ...)` only renames that one endpoint:

  ```lean
  @[db_query_permission customer:query and invoice:query,
    db_query_ops { tenantId : (eq, any) },
    db_subquery (reads := [Invoice], postgres := r#"SELECT ..."#)]
  public structure CustomerInvoiceSummary where
    tenantId : UserService.TenantId
    ...
  ```

  With that, `GET /api/customer-invoice-summaries` and `GET /api/customers?q={"include":{"invoiceSummary":{}}}` both require `customer:query` and `invoice:query` (deduplicated when the root and included model share a permission). Each permission is validated at compile time as lowercase `scope:action` with no duplicates; an explicit `(permission := ...)` on `globalQueryRoute`/`tenantQueryRoute` still wins over the model attribute.

Under the hood, `queryRoute` composes `AppFrame.Repository.Queryable.Api.publicQueryRoute` with `AppFrame.Repository.withQueryAuthorizer`, while `globalQueryRoute` and `tenantQueryRoute` compose `publicQueryRoute` with `AppFrame.UserService.Permissions.withGlobalQueryAuth` and `withTenantQueryAuth`. Derived query routes use `AppFrame.Db` and default to `batchable := true` and `transactional := true`, so they participate in `POST /api/batch` transactions with read-your-writes visibility.

## Subquery-Backed Queryables (`@[db_subquery]`)

Not every read endpoint maps 1:1 to a physical table. Aggregated views, `GROUP BY` summaries, and multi-table reporting projections can derive `DbQueryable` directly from an inline SQL subquery using `@[db_subquery (reads := [Invoice], postgres := "...", sqlite := "...")]`, without deriving `DbTable` or `DbInsertable`:

```lean
@[db_order (invoiceCount, totalAmount, tiebreaker := [tenantId, customerId]),
  db_query_ops {
    tenantId, customerId : (eq, any),
    totalAmount : (eq, gt, gte, lt, lte, between)
  },
  db_subquery (reads := [Invoice], postgres := r#"
    SELECT
      i."tenantId",
      i."customerId",
      COUNT(*) AS "invoiceCount",
      COALESCE(SUM(i."totalAmount"), 0)::BIGINT AS "totalAmount"
    FROM "invoices" i
    WHERE i."deletedAt" IS NULL
      AND i."customerId" IS NOT NULL
    GROUP BY i."tenantId", i."customerId"
  "#)]
public structure CustomerInvoiceSummary where
  tenantId : UserService.TenantId
  customerId : CustomerId
  invoiceCount : Int64 := 0
  totalAmount : Money := { amount := 0 }
  deriving AppFrame.Payload, DbQueryable
```

The optional `reads` list names the table models used across backend variants. Omitting it is equivalent to `reads := []` and skips table dependency checks for that subquery. Lean checks that each model has a `Sql.Table` instance. AppFrame does not infer dependencies from SQL text.

For [service databases](service-databases.md), register `.subquery CustomerInvoiceSummary` once. Schema validation checks the declared dependencies against the tables on that database.

At runtime, `renderSelect` wraps the subquery as `FROM (<sql>) AS "__appframe_src"` and applies outer `SELECT`, `WHERE`, `ORDER BY`, `LIMIT`, and `OFFSET` clauses on top. Subquery-backed models compose identically with `Query M`, `QueryPlan`, `Relations.Relation` / `QueryGraph` (as both source and target of `include`s), `@[projection_of M]`, `queryRoute`, tenant-scoped `Permissions`, and SDK schema generation.

The example supplies only PostgreSQL SQL. Planning it for SQLite fails with `PlanError.missingSubqueryVariant`. See [the SQLite guide](sqlite.md) for a two-dialect example.

- **Double-quote camelCase aliases**: PostgreSQL folds unquoted identifiers to lowercase, so output columns with camelCase names must be quoted (e.g. `AS "totalAmount"`) to match `SchemaNaming` column names.
- **Cast `SUM` / `COUNT` types when needed**: PostgreSQL `SUM(bigint)` returns `NUMERIC`, whereas `Int64` (and `Money`) decodes `BIGINT`. Cast explicitly with `::BIGINT` where appropriate.
- **Parameterless SQL**: the subquery itself cannot contain `$1, $2` placeholders because outer `filters`, `limit`, and `offset` bind starting at `$1`.
- **Tie-breaker `ORDER BY`**: use `tiebreaker := [...]` inside `@[db_order ...]` (for example `@[db_order (totalAmount, tiebreaker := [tenantId, customerId])]`, or `@[db_order (tiebreaker := [tenantId, customerId])]` when no columns are user-sortable, or `tiebreaker := []` to disable tie-breaking). When omitted, tables default to their primary key and subqueries default to `["id"]` if an `id` field is present (otherwise `[]`).
- **Mutually exclusive with `DbTable`**: `@[db_subquery]` cannot be combined with `DbTable` / `AppFrame.Sql.Table`, so subquery models never emit `CREATE TABLE` DDL or `DbInsertable` routes.

## Caveats and Current Scope

- **Automatic primary key tie-breaker**: `renderSelect` appends `ORDER BY` primary key column(s) `ASC` when not already present so `limit`/`offset` pagination is deterministic.
- **`queryModels` vs `queryProjections` vs `queryInto`**: `db.queryModels` rejects partial `select` and `include`; use `queryProjections` for dynamic/HTTP queries (`M.Projection` with `Present α`), or `queryInto` with `@[projection_of M]` for static Lean DTOs (see [Typed Query Projections](typed-query-projections.md)).
- **Safety bounds (`QueryLimits`)**: defaults are `defaultLimit = 50`, `maxLimit = 200`, `maxFilterDepth = 16`, `maxFilterNodes = 128`, `maxIncludeDepth = 3`.
- **Typed SDK generation**: `queryRoute` / `publicQueryRoute` automatically populate `RouteMeta.queryRoute`, `querySchema`, and `outputSchema` from the model's `QueryGraph`, so `AppFrame.SDK` emits typed `{Entity}Query` / `{Entity}Filter` / `{Entity}Projection` Zod v4 schemas and `select`/`include`-narrowed TypeScript operations.
