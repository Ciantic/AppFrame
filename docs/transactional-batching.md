# Transactional Batching

`AppFrame.Batching` adds a `POST` batch endpoint at a path you choose such as `/api/batch` that lets a client combine independent API calls and atomic multi-step database workflows in a single HTTP request.

Instead of re-implementing Axum's URL path router in Lean, batch entries dispatch in-process by `operationId`. Each sub-request still runs through the route's full compiled `Handler S` — including `middleware`, JSON/query parsing, `Validatable` checks, and `afterValidation` permission checks — so endpoints behave the same way whether called directly or inside a batch.

## How `TxNestable` and `State.WithTxState` Work Together

For an application that uses batch transactions, the application state holds a `SQLx.TxNestable` field initialized from the connection pool at startup:

```lean
private structure AppState where
  tx : SQLx.TxNestable
  deriving State.FromState, State.WithTxState
```

```lean
SQLx.withPool url fun pool => do
  let state : AppState := { tx := SQLx.TxNestable.fromPool pool }
  let router ← HTTP.Router.empty
    |>.addRoute createOrder.route
    |>.addRoute addOrderItem.route
    |>.addRoute listOrders.route
    |>.withBatching "/api/batch"
  let server := HTTP.Server.withState state
    |>.addEndpoints router.toEndpoints
  server.serve addr
```

Two deriving clauses do different jobs here:

- **`deriving State.FromState`** lets handlers extract `SQLx.TxNestable` from `AppState` on normal requests. When `tx` is created with `TxNestable.fromPool pool`, it lazily runs queries on the pool until a transaction is actually started.
- **`deriving State.WithTxState`** is only needed if you call `.withBatching`. It teaches `BatchExecutor` how to swap an active transaction or savepoint into `AppState` (`{ s with tx := activeTx }`) for the duration of a transaction block, so every sub-request inside that block shares the same database transaction.

If you do not use `Router.withBatching`, `State.WithTxState` is optional and `deriving State.FromState` alone is enough.

## Compile-Time Safety and Opt-Outs

`AppFrame.HTTP` has no dependency on `AppFrame.SQLx`. Instead, `AppFrame.Batching` registers a compile-time check via `HTTP.registerTransactionalCheck` so `@[http_route ...]` can record whether each route is safe to run inside a database transaction.

A route is marked `transactional := true` only when its handler takes `SQLx.TxNestable` and does **not** take `SQLx.Pool`. That way, a handler that talks directly to `SQLx.Pool` (bypassing the active transaction) or has no DB handle at all (like a health check) is caught before execution and rejected with `400 Bad Request` if someone puts it inside a `transaction` block.

Every `@[http_route ...]` declaration also gets a default `operationId` equal to its unqualified Lean function name (such as `createOrder`). `Router.withBatching` indexes all registered routes by `operationId` and fails fast at startup if two routes have the same `operationId`. You can customize or opt out per route:

- **`@[http_operation_id "customName"]`** — overrides the default `operationId` when two modules define functions with the same name.
- **`@[http_not_batchable]`** — prevents the route from being called via `/api/batch` at all.
- **`@[http_not_transactional]`** — allows the route at the root level of a batch, but forbids it inside `transaction` blocks (useful for endpoints with external side effects like sending emails or webhooks that cannot be rolled back).

## Regular Batches, Transactions, and Savepoints

A `POST /api/batch` payload is a JSON array of entries, where each entry is either a single `"request"` (default when `kind` is omitted) or a `"transaction"` block containing nested `operations`.

- **Regular (non-transactional) root entries** run sequentially against the outer `AppState`. Each entry is independent: if one returns `422` or `500`, later root entries still run.
- **Top-level `"transaction"` entries** open a PostgreSQL transaction via `TxNestable.withTxIf`. If every child succeeds (`status < 400` and no thrown `IO.Error`), the transaction commits (`"committed": true`). If any child returns HTTP `>= 400` or throws an `IO.Error` (reported as status `500`), execution of that block stops immediately and rolls back (`"committed": false`).
- **Nested `"transaction"` entries** open a PostgreSQL `SAVEPOINT` on the enclosing transaction. By default (`"abortParentOnFailure": false`), if a nested block fails, only its savepoint rolls back and the outer transaction continues. Setting `"abortParentOnFailure": true` makes a nested failure also abort and roll back the enclosing transaction.
- **Handlers with internal `tx.withTx`** compose naturally: when called standalone they start a root transaction, and when called inside a batch transaction they create a savepoint.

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

Two current limitations to keep in mind:

- `Router.withBatching` does not attach an outer authentication guard to `/api/batch` itself because `Batching` is decoupled from `AppFrame.UserService.Permissions`. To authenticate `/api/batch` once and share the `Principal` with every sub-request, build an authenticated `HTTP.Router`, call `authed.withBatching "/api/batch"`, and mount it with `router.scope UserService.Permissions.authenticate authed`.
- `membershipTenantChecker` in [Membership.lean](../AppFrame/UserService/Permissions/Membership.lean) currently queries `SQLx.Pool` rather than `SQLx.TxNestable`, so `@[tenant_permission]` checks in later steps of a batch transaction will not see uncommitted membership rows inserted earlier in the same transaction.

## Runnable Example

[ExampleTransactionalBatching/Main.lean](../ExampleTransactionalBatching/Main.lean) demonstrates a two-table (`orders`, `order_items`) service with `http_not_batchable`, `http_not_transactional`, `Validatable` failures, internal `tx.withTx`, and ready-to-copy `curl` commands at the bottom of the file:

```bash
lake exe example-transactional-batching
```
