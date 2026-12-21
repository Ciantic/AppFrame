# Transactional Batching

`AppFrame.Batching` adds a `POST` batch endpoint at a path you choose such as `/api/batch` that lets a client combine independent API calls and atomic multi-step database workflows in a single HTTP request.

Instead of re-implementing URL path routing in Lean, batch entries dispatch in-process by `operationId`. Each sub-request still runs through the route's full compiled `Handler S` — including `middleware`, JSON/query parsing, `Validatable` checks, and `afterValidation` permission checks — so endpoints behave the same way whether called directly or inside a batch.

## How the executor chooses a database

For [service databases](service-databases.md), derive `State.Stateful, DatabaseState` on the application state. Before running any request, the executor resolves every service used by an outer transaction and its nested blocks. All services must share one physical field. A mixed block rejects the entire batch with HTTP 400. Separate outer blocks can use different databases.

For a single pool selected at runtime, explicitly register its `Db` field as the transaction owner.

```lean
private structure AppState where
  db : AppFrame.Db
  deriving State.Stateful

private instance : DatabaseState AppState := .single _
```

```lean
SQLx.withPool url fun pool => do
  let state : AppState := { db := pool }
  let router ← Api.Router.empty
    |>.addRoute createOrder.route
    |>.addRoute addOrderItem.route
    |>.addRoute listOrders.route
    |>.withBatching "/api/batch"
  let server := HTTP.Server.withState state
    |>.addEndpoints router.toHttpEndpoints
  server.serve addr
```

`deriving State.Stateful` generates both `FromState AppState AppFrame.Db` (so handlers extract `db` on normal requests) and `SetState AppState AppFrame.Db` (so `BatchExecutor` can swap an active transaction or savepoint into `AppState` via `{ s with db := activeTx }` for the duration of a transaction block, even when wrapped in `State.WithCtx`). Every sub-request inside that block then shares the same database transaction.

## Compile-Time Safety and Opt-Outs

`AppFrame.Api` has no dependency on `AppFrame.SQLx`. Instead, `AppFrame.Batching` registers a compile-time check via `Api.registerTransactionalCheck` so `@[api_route]` / `@[http_route ...]` can record whether each route is safe to run inside a database transaction.

A route is marked `transactional := true` when its handler takes a `DbFor` or `AppFrame.Db` parameter. Inside a `transaction` block, the batch executor swaps the active transaction into `AppState` via `SetState`, so the `Db` the handler receives runs in that transaction. Handlers with no database handle at all (like a health check) are rejected with `400 Bad Request` if someone puts them inside a `transaction` block.

Only that one field is swapped. A `Db` captured anywhere else, such as in a closure or a service object built at startup, keeps talking to the pool and bypasses the transaction (see [State, SQLx, and Native FFI](state-and-sqlx.md#postgresql-pools-and-transactions-appframesqlx)).

Every `@[http_route ...]` declaration also gets a default `operationId` equal to its unqualified Lean function name (such as `createOrder`). `Router.withBatching` indexes all registered routes by `operationId` and fails fast at startup if two routes have the same `operationId`. You can customize or opt out per route:

- **`@[operation_id "customName"]`** — overrides the default `operationId` when two modules define functions with the same name.
- **`@[not_batchable]`** — prevents the route from being called via `/api/batch` at all.
- **`@[not_transactional]`** — allows the route at the root level of a batch, but forbids it inside `transaction` blocks (useful for endpoints with external side effects like sending emails or webhooks that cannot be rolled back).

## Regular Batches, Transactions, and Savepoints

A `POST /api/batch` payload is a JSON array of entries, where each entry is either a single `"request"` (default when `kind` is omitted) or a `"transaction"` block containing nested `operations`.

- **Regular (non-transactional) root entries** run sequentially against the outer `AppState`. Each entry is independent: if one returns `422` or `500`, later root entries still run.
- **Top-level `"transaction"` entries** open a transaction on the selected database via `Db.withTxIf`. If every child succeeds (`status < 400` and no thrown `IO.Error`), the transaction commits (`"committed": true`). If any child returns HTTP `>= 400` or throws an `IO.Error` (reported as status `500`), execution of that block stops immediately and rolls back (`"committed": false`).
- **Nested `"transaction"` entries** open a `SAVEPOINT` on the enclosing transaction. By default (`"abortParentOnFailure": false`), if a nested block fails, only its savepoint rolls back and the outer transaction continues. Setting `"abortParentOnFailure": true` makes a nested failure also abort and roll back the enclosing transaction.
- **Handlers with internal `db.withTx`** compose naturally: when called standalone they start a root transaction, and when called inside a batch transaction they create a savepoint.

For example, a single request can create an order, add items, finalize it atomically, and then read back the committed orders at the root level:

```json
[
  {
    "id": "tx1",
    "kind": "transaction",
    "operations": [
      { "id": "o1", "operationId": "createOrder", "body": { "id": "ord-1", "customer": "Acme" } },
      { "id": "i1", "operationId": "addOrderItem", "body": { "id": "item-1", "orderId": "ord-1", "description": "Widget", "amount": 100 } },
      { "id": "fin", "operationId": "finalizeOrder", "body": { "orderId": "ord-1" } }
    ]
  },
  { "id": "read", "operationId": "listOrders" }
]
```

Before running any operations, `BatchExecutor` validates the whole payload (rejecting empty batches, duplicate `id`s, unknown or non-batchable `operationId`s, non-transactional routes inside transactions, and requests exceeding `BatchOptions.maxOperations` or `BatchOptions.maxTransactionDepth`) with `400 Bad Request`. You can pass custom `BatchOptions` as the second argument to `Router.withBatching "/api/batch" { maxOperations := 50 }`.

## Authentication and Permissions

`BatchExecutor` forwards the outer request's headers (such as `Authorization`, `Cookie`, and `X-User`) to every sub-request, stripping only transport and body headers (`content-type`, `content-length`, `transfer-encoding`, `host`, `accept`). As a result:

- Each sub-request runs its own `@[global_permission]`, `@[tenant_permission]`, `Require`, and `TenantAuthorized` checks.
- A `401` or `403` inside a `transaction` block is treated like any other `>= 400` status and rolls back the transaction or savepoint.

Two details affect authorization inside a batch.

- `Router.withBatching` does not attach an outer authentication guard to `/api/batch` itself because `Batching` is decoupled from `AppFrame.UserService.Permissions`. To authenticate `/api/batch` once and share the `Principal` with every sub-request, build an authenticated `Api.Router`, call `authed.withBatching "/api/batch"`, and mount it with `router.scope UserService.Permissions.authenticate authed`.
- `ScopedPermissionChecker.memberships` reads grants on the current session. Earlier changes in the block are visible. A checker that captures a pool bypasses this behavior. See [Permissions](permissions.md#practical-caveats).

## Runnable Example

[ExampleTransactionalBatching/Main.lean](../ExampleTransactionalBatching/Main.lean) demonstrates a two-table (`orders`, `order_items`) service with `not_batchable`, `not_transactional`, `Validatable` failures, internal `db.withTx`, and ready-to-copy `curl` commands at the bottom of the file:

```bash
lake exe example-transactional-batching
```
