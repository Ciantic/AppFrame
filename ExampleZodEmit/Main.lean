module

import AppFrame
import AppFrame.HTTP
import AppFrame.SDK
import AppFrame.Payload
import AppFrame.Transparent
import AppFrame.State

open AppFrame

/-! ## Custom primitives & branded wrappers -/

private structure CustomerId where
  value : Primitives.Uuid
  deriving Transparent

private structure Cents where
  amount : Int64
  deriving Repr, BEq

private instance : Lean.ToJson Cents where
  toJson c := AppFrame.Json.int64AsStringToJson c.amount

private instance : Lean.FromJson Cents where
  fromJson? j := Cents.mk <$> AppFrame.Json.int64AsStringFromJson? j

private instance : Validation.Validatable Cents where
  validate := pure

private instance : Zod.ZodSchema Cents where
  schema := Zod.ZodExpr.int64AsBigInt |>.branded "Cents" (some "Monetary amount in minor units (bigint in JS, decimal string on the wire).")

/-! ## Enums & discriminated unions -/

private inductive CustomerStatus where
  | active
  | suspended
  | archived
  deriving Payload

private inductive ContactMethod where
  | email (address : Primitives.EmailAddress)
  | phone (number : String) (smsEnabled : Bool)
  | noContact
  deriving Payload

/-! ## Request & response payloads -/

private structure ListCustomersQuery where
  search : Option String := none
  status : Option CustomerStatus := none
  limit : Option Nat := none
  deriving Payload

private structure CreateCustomerInput where
  name : String
  email : Primitives.EmailAddress
  language : Primitives.LanguageCode
  preferredContact : ContactMethod
  creditLimit : Cents
  taxRate : Primitives.Decimal 5 2
  deriving Payload

private structure CustomerDto where
  id : CustomerId
  name : String
  email : Primitives.EmailAddress
  status : CustomerStatus
  preferredContact : ContactMethod
  balance : Cents
  version : Primitives.Version
  createdAt : Primitives.CreatedAt
  tags : Array String
  deriving Payload

private structure HealthStatus where
  ok : Bool
  service : String
  deriving Payload

/-! ## Domain errors -/

@[http_error duplicateEmail 409 "A customer with this email already exists"]
private inductive CustomerError where
  | duplicateEmail (email : Primitives.EmailAddress)
  | creditLimitExceeded (requested : Cents)
  deriving Repr, BEq, HTTP.HttpError

/-! ## Routes across two routers with different state types -/

private structure CustomerServiceState where
  serviceName : String
  deriving State.FromState

@[http_route post "/api/customers"]
private def createCustomer (input : CreateCustomerInput) (_state : CustomerServiceState) :
    Except CustomerError CustomerDto :=
  .ok { id := { value := { value := "00000000-0000-4000-8000-000000000001" } }
        name := input.name
        email := input.email
        status := .active
        preferredContact := input.preferredContact
        balance := input.creditLimit
        version := { value := 1 }
        createdAt := { value := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0 }
        tags := #["new"] }

@[http_route get "/api/customers", http_query_param query]
private def listCustomers (query : ListCustomersQuery) : Array CustomerDto :=
  let _ := query
  #[]

@[http_route get "/health", http_not_batchable]
private def healthCheck : HealthStatus :=
  { ok := true, service := "example-zod-emit" }

private def customerRouter : HTTP.Router CustomerServiceState :=
  HTTP.Router.empty
    |>.addRoute createCustomer.route
    |>.addRoute listCustomers.route

private def systemRouter : HTTP.Router Unit :=
  HTTP.Router.empty
    |>.addRoute healthCheck.route

private def findArgValue (flag : String) : List String → Option String
  | [] => none
  | [_] => none
  | a :: b :: rest => if a == flag then some b else findArgValue flag (b :: rest)

public def main (args : List String) : IO Unit := do
  let emitWireTypes := args.contains "--wire-types"
  let schemasRes := do
    let s ← SDK.RouterSchemas.empty.addRouter customerRouter
    s.addRouter systemRouter

  match schemasRes with
  | .error err =>
    IO.eprintln s!"Failed to extract Zod schemas: {err}"
    IO.Process.exit 1
  | .ok schemas =>
    if let some outDir := findArgValue "--emit-sdk" args then
      schemas.writeTsSdk outDir (opts := { zod := { emitWireTypes } })
      IO.println s!"Wrote TypeScript SDK files to {outDir}"
      return

    IO.println (schemas.emitZodTs (opts := { emitWireTypes }))
    if args.contains "--routes" then
      IO.println "// --- Extracted route schema references ---"
      for r in schemas.routes do
        let op := r.metadata.operationId.getD "<anonymous>"
        let q := r.metadata.querySchema |>.map (·.renderRef) |>.getD "none"
        let b := r.metadata.bodySchema |>.map (·.renderRef) |>.getD "none"
        let o := r.metadata.outputSchema |>.map (·.renderRef) |>.getD "none"
        IO.println s!"// {r.method} {r.path} ({op}) | query={q} | body={b} | output={o}"
