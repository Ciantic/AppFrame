module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.Runner
import AppFrame.Runner.PgtestServer

open AppFrame
open AppFrame.Runner

private structure AppState where
  tx : SQLx.TxNestable
  deriving State.FromState, State.WithTxState

private structure CreateOrderInput where
  id : String
  customer : String
  deriving Lean.FromJson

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
  deriving Lean.FromJson

private instance : Validation.Validatable AddOrderItemInput where
  validate x :=
    AddOrderItemInput.mk
      <$> Validation.field "id" (Validation.trimmedNonEmpty x.id)
      <*> Validation.field "orderId" (Validation.trimmedNonEmpty x.orderId)
      <*> Validation.field "description" (Validation.trimmedNonEmpty x.description)
      <*> Validation.field "amount" (Validation.check (x.amount > 0) "positive" "must be greater than 0" x.amount)

private structure FinalizeOrderInput where
  orderId : String
  deriving Lean.FromJson

private instance : Validation.Validatable FinalizeOrderInput where
  validate x :=
    FinalizeOrderInput.mk
      <$> Validation.field "orderId" (Validation.trimmedNonEmpty x.orderId)

private structure OrderResponse where
  id : String
  status : String
  deriving Lean.ToJson

private structure OrderItemResponse where
  id : String
  orderId : String
  description : String
  amount : Int
  deriving Lean.ToJson

@[http_route text get "/health", http_not_batchable]
private def health : String :=
  "ok"

@[http_route get "/server-info", http_not_transactional]
private def serverInfo (tx : SQLx.TxNestable) : IO String :=
  tx.query "SELECT current_schema()::text AS schema"

@[http_route post "/orders"]
private def createOrder (input : CreateOrderInput) (tx : SQLx.TxNestable) : IO OrderResponse := do
  let _ ← tx.execute
    "INSERT INTO orders (id, customer, status) VALUES ($1, $2, 'DRAFT')"
    #[.text input.id, .text input.customer]
  pure { id := input.id, status := "DRAFT" }

@[http_route post "/order-items"]
private def addOrderItem (input : AddOrderItemInput) (tx : SQLx.TxNestable) : IO OrderItemResponse := do
  let _ ← tx.execute
    "INSERT INTO order_items (id, order_id, description, amount) VALUES ($1, $2, $3, $4)"
    #[.text input.id, .text input.orderId, .text input.description, .int32 (Int32.ofInt input.amount)]
  pure { id := input.id, orderId := input.orderId, description := input.description, amount := input.amount }

@[http_route post "/orders/finalize"]
private def finalizeOrder (input : FinalizeOrderInput) (tx : SQLx.TxNestable) : IO OrderResponse :=
  tx.withTx fun inner => do
    let affected ← inner.execute
      "UPDATE orders SET status = 'FINALIZED' WHERE id = $1"
      #[.text input.orderId]
    if affected == 0 then
      throw <| IO.userError s!"Order '{input.orderId}' not found"
    pure { id := input.orderId, status := "FINALIZED" }

@[http_route get "/orders"]
private def listOrders (tx : SQLx.TxNestable) : IO Lean.Json := do
  let raw ← tx.query
    "SELECT o.id, o.customer, o.status,
            COALESCE(
              (SELECT json_agg(json_build_object('id', i.id, 'description', i.description, 'amount', i.amount) ORDER BY i.id)
               FROM order_items i WHERE i.order_id = o.id),
              '[]'::json
            ) AS items
     FROM orders o
     ORDER BY o.id"
  match Lean.Json.parse raw with
  | .ok json => pure json
  | .error err => throw <| IO.userError s!"Invalid JSON from query: {err}"

private def ensureSchema (pool : SQLx.Pool) : IO Unit := do
  let _ ← pool.execute
    "CREATE TABLE IF NOT EXISTS orders (
       id TEXT PRIMARY KEY,
       customer TEXT NOT NULL,
       status TEXT NOT NULL
     )"
  let _ ← pool.execute
    "CREATE TABLE IF NOT EXISTS order_items (
       id TEXT PRIMARY KEY,
       order_id TEXT NOT NULL REFERENCES orders(id),
       description TEXT NOT NULL,
       amount INT4 NOT NULL
     )"

public def main : IO Unit := do
  let url ← match (← IO.getEnv "DATABASE_URL") with
    | some envUrl => pure envUrl
    | none => PgtestServer.start
  SQLx.withPool url fun pool => do
    ensureSchema pool
    let state : AppState := { tx := SQLx.TxNestable.fromPool pool }
    let addr := "127.0.0.1:3000"
    IO.println s!"Listening on http://{addr}"
    IO.println "Routes:"
    IO.println s!"  GET  http://{addr}/health          (http_not_batchable)"
    IO.println s!"  GET  http://{addr}/server-info     (http_not_transactional)"
    IO.println s!"  POST http://{addr}/orders          (createOrder)"
    IO.println s!"  POST http://{addr}/order-items     (addOrderItem)"
    IO.println s!"  POST http://{addr}/orders/finalize (finalizeOrder)"
    IO.println s!"  GET  http://{addr}/orders          (listOrders)"
    IO.println s!"  POST http://{addr}/api/batch       (batch)"
    let server ← HTTPServer.Server.withState state
      |>.addRoute health.route
      |>.addRoute serverInfo.route
      |>.addRoute createOrder.route
      |>.addRoute addOrderItem.route
      |>.addRoute finalizeOrder.route
      |>.addRoute listOrders.route
      |>.withBatching
    server.serve addr
