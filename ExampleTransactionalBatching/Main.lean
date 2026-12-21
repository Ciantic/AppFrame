module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.State
import AppFrame.HTTP
import AppFrame.Payload
import AppFrame.Postgres
import AppFrame.SQLx
import AppFrame.Batching
import AppFrame.FFI.PgtestServer

open AppFrame

private structure AppState where
  db : AppFrame.Db .postgres
  deriving State.Stateful

private instance : DatabaseState AppState := .single (b := .postgres) _

private structure CreateOrderInput where
  id : String
  customer : String
  deriving Payload

private instance : Validation.Validatable CreateOrderInput where
  validate x :=
    CreateOrderInput.mk
      <$> Validation.field "id" (Validation.trimmedNonEmpty x.id)
      <*> Validation.field "customer" (Validation.trimmedNonEmpty x.customer)

private structure AddOrderItemInput where
  id : String
  orderId : String
  description : String
  amount : Int
  deriving Payload

private instance : Validation.Validatable AddOrderItemInput where
  validate x :=
    AddOrderItemInput.mk
      <$> Validation.field "id" (Validation.trimmedNonEmpty x.id)
      <*> Validation.field "orderId" (Validation.trimmedNonEmpty x.orderId)
      <*> Validation.field "description" (Validation.trimmedNonEmpty x.description)
      <*> Validation.field "amount" (Validation.check (x.amount > 0) "positive" "must be greater than 0" x.amount)

private structure FinalizeOrderInput where
  orderId : String
  deriving Payload

private instance : Validation.Validatable FinalizeOrderInput where
  validate x :=
    FinalizeOrderInput.mk
      <$> Validation.field "orderId" (Validation.trimmedNonEmpty x.orderId)

private structure OrderResponse where
  id : String
  status : String
  deriving Payload

private structure OrderItemResponse where
  id : String
  orderId : String
  description : String
  amount : Int
  deriving Payload

@[http_route text get "/health", not_batchable]
private def health : String :=
  "ok"

@[http_route get "/server-info", not_transactional]
private def serverInfo (db : AppFrame.Db .postgres) : IO Lean.Json := do
  let rows ← db.query "SELECT current_schema()::text AS schema"
  return Lean.toJson rows

@[http_route post "/orders"]
private def createOrder (db : AppFrame.Db .postgres) (input : CreateOrderInput) : IO OrderResponse := do
  let _ ← db.execute
    "INSERT INTO orders (id, customer, status) VALUES ($1, $2, 'DRAFT')"
    #[.text input.id, .text input.customer]
  pure { id := input.id, status := "DRAFT" }

@[http_route post "/order-items"]
private def addOrderItem (db : AppFrame.Db .postgres) (input : AddOrderItemInput) : IO OrderItemResponse := do
  let _ ← db.execute
    "INSERT INTO order_items (id, order_id, description, amount) VALUES ($1, $2, $3, $4)"
    #[.text input.id, .text input.orderId, .text input.description, .int32 (Int32.ofInt input.amount)]
  pure { id := input.id, orderId := input.orderId, description := input.description, amount := input.amount }

@[http_route post "/orders/finalize"]
private def finalizeOrder (db : AppFrame.Db .postgres) (input : FinalizeOrderInput) : IO OrderResponse :=
  db.withTx fun inner => do
    let affected ← inner.execute
      "UPDATE orders SET status = 'FINALIZED' WHERE id = $1"
      #[.text input.orderId]
    if affected == 0 then
      throw <| IO.userError s!"Order '{input.orderId}' not found"
    pure { id := input.orderId, status := "FINALIZED" }

@[http_route get "/orders"]
private def listOrders (db : AppFrame.Db .postgres) : IO Lean.Json := do
  let rows ← db.query
    "SELECT o.id, o.customer, o.status,
            COALESCE(
              (SELECT json_agg(json_build_object('id', i.id, 'description', i.description, 'amount', i.amount) ORDER BY i.id)
               FROM order_items i WHERE i.order_id = o.id),
              '[]'::json
            ) AS items
     FROM orders o
     ORDER BY o.id"
  return Lean.toJson rows

private def ensureSchema (db : AppFrame.Db .postgres) : IO Unit := do
  let _ ← db.execute
    "CREATE TABLE IF NOT EXISTS orders (
       id TEXT PRIMARY KEY,
       customer TEXT NOT NULL,
       status TEXT NOT NULL
     )"
  let _ ← db.execute
    "CREATE TABLE IF NOT EXISTS order_items (
       id TEXT PRIMARY KEY,
       order_id TEXT NOT NULL REFERENCES orders(id),
       description TEXT NOT NULL,
       amount INT4 NOT NULL
     )"

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => FFI.PgtestServer.start
  SQLx.withPool url (target := .postgres) fun pool => do
    ensureSchema pool
    let state : AppState := { db := pool }
    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println "Routes:"
    IO.println s!"  GET  http://{addr}/health          (not_batchable)"
    IO.println s!"  GET  http://{addr}/server-info     (not_transactional)"
    IO.println s!"  POST http://{addr}/orders          (createOrder)"
    IO.println s!"  POST http://{addr}/order-items     (addOrderItem)"
    IO.println s!"  POST http://{addr}/orders/finalize (finalizeOrder)"
    IO.println s!"  GET  http://{addr}/orders          (listOrders)"
    IO.println s!"  POST http://{addr}/api/batch       (batch)"
    let router ← Api.Router.empty
      |>.addRoute health.route
      |>.addRoute serverInfo.route
      |>.addRoute createOrder.route
      |>.addRoute addOrderItem.route
      |>.addRoute finalizeOrder.route
      |>.addRoute listOrders.route
      |>.withBatching "/api/batch"
    let server := HTTP.Server.withState state
      |>.addEndpoints router.toHttpEndpoints
    server.serve addr

/-
Example curl commands (run against `lake exe example-transactional-batching`):

1. Regular (non-transactional) batch — independent root operations run sequentially;
   a failure in one entry (422) does not stop later entries, and `@[not_transactional]`
   endpoints like `serverInfo` are allowed at the root level:
curl -sS -X POST http://127.0.0.1:3000/api/batch \
  -H "Content-Type: application/json" \
  -d '[
    {"id": "info", "operationId": "serverInfo"},
    {"id": "bad", "operationId": "addOrderItem", "body": {"id": "x", "orderId": "ord-1", "description": "", "amount": 0}},
    {"id": "read", "operationId": "listOrders"}
  ]'

2. Mixed batch (`[transaction [...], listOrders]`) — atomic commit:
curl -sS -X POST http://127.0.0.1:3000/api/batch \
  -H "Content-Type: application/json" \
  -d '[
    {
      "id": "tx1",
      "kind": "transaction",
      "operations": [
        {"id": "o1", "operationId": "createOrder", "body": {"id": "ord-1", "customer": "Acme"}},
        {"id": "i1", "operationId": "addOrderItem", "body": {"id": "item-1", "orderId": "ord-1", "description": "Widget", "amount": 100}},
        {"id": "i2", "operationId": "addOrderItem", "body": {"id": "item-2", "orderId": "ord-1", "description": "Gadget", "amount": 250}},
        {"id": "fin", "operationId": "finalizeOrder", "body": {"orderId": "ord-1"}}
      ]
    },
    {"id": "read", "operationId": "listOrders"}
  ]'

3. Mixed batch (`[transaction [...], listOrders]`) — full rollback on 422 (`ord-2` is not persisted):
curl -sS -X POST http://127.0.0.1:3000/api/batch \
  -H "Content-Type: application/json" \
  -d '[
    {
      "id": "tx-rb",
      "kind": "transaction",
      "operations": [
        {"id": "o2", "operationId": "createOrder", "body": {"id": "ord-2", "customer": "Beta"}},
        {"id": "bad-item", "operationId": "addOrderItem", "body": {"id": "item-bad", "orderId": "ord-2", "description": "Freebie", "amount": 0}}
      ]
    },
    {"id": "read", "operationId": "listOrders"}
  ]'

4. Nested savepoint rollback (`abortParentOnFailure` defaults to false; `item-tmp` rolls back while `ord-3` + `item-3` commit):
curl -sS -X POST http://127.0.0.1:3000/api/batch \
  -H "Content-Type: application/json" \
  -d '[
    {
      "id": "tx-outer",
      "kind": "transaction",
      "operations": [
        {"id": "o3", "operationId": "createOrder", "body": {"id": "ord-3", "customer": "Gamma"}},
        {
          "id": "tx-inner",
          "kind": "transaction",
          "operations": [
            {"id": "tmp-item", "operationId": "addOrderItem", "body": {"id": "item-tmp", "orderId": "ord-3", "description": "Temp", "amount": 50}},
            {"id": "bad", "operationId": "addOrderItem", "body": {"id": "item-bad2", "orderId": "ord-3", "description": "", "amount": -1}}
          ]
        },
        {"id": "kept-item", "operationId": "addOrderItem", "body": {"id": "item-3", "orderId": "ord-3", "description": "Kept", "amount": 300}}
      ]
    },
    {"id": "read", "operationId": "listOrders"}
  ]'

5. Opt-out rejections (HTTP 400):
curl -sS -X POST http://127.0.0.1:3000/api/batch \
  -H "Content-Type: application/json" \
  -d '[{"operationId": "health"}]'

curl -sS -X POST http://127.0.0.1:3000/api/batch \
  -H "Content-Type: application/json" \
  -d '[{"kind": "transaction", "operations": [{"operationId": "serverInfo"}]}]'
-/
