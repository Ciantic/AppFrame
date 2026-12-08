module

import AppFrame
import AppFrame.State
import AppFrame.HTTP
import AppFrame.SDK
import AppFrame.Repository.Queryable.SDK
public import AppFrameTests.Harness

namespace AppFrameTests.SDK.TypeScript

open AppFrameTests.Harness

private structure SdkTestState where
  label : String
  deriving AppFrame.State.FromState

private structure CreateContactInput where
  email : AppFrame.Primitives.EmailAddress
  name : String
  deriving AppFrame.Payload

private structure ContactDto where
  email : AppFrame.Primitives.EmailAddress
  name : String
  deriving AppFrame.Payload

private structure SearchQueryInput where
  search : String
  deriving AppFrame.Payload

private structure SearchBodyInput where
  count : Nat
  deriving AppFrame.Payload

private structure SearchOutput where
  ok : Bool
  deriving AppFrame.Payload

@[http_route post "/contacts"]
private def createContactRoute (body : CreateContactInput) : ContactDto :=
  { email := body.email, name := body.name }

@[http_route get "/contacts"]
private def listContactsRoute : Array ContactDto :=
  #[]

@[http_route post "/search", http_query_param query, http_body_param body]
private def searchRoute (query : SearchQueryInput) (body : SearchBodyInput)
    (state : SdkTestState) : IO SearchOutput :=
  pure { ok := !query.search.isEmpty && body.count > 0 && !state.label.isEmpty }

@[http_route get "/ping"]
private def pingRoute : String :=
  "pong"

@[test "API spec extraction."]
public def testApiSpecExtraction : IO Unit := do
  let contactRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute createContactRoute.route
    |>.addRoute listContactsRoute.route
  let stateRouter : AppFrame.HTTP.Router SdkTestState := AppFrame.HTTP.Router.empty
    |>.addRoute searchRoute.route
    |>.addRoute pingRoute.route

  -- Single router extraction
  let contactSpec ←
    match AppFrame.SDK.ApiSpec.fromRouter contactRouter with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"FAIL [apiSpec]: unexpected error: {err}"
  assertEq "contactRouter schema names" contactSpec.registry.names
    #["EmailAddress", "CreateContactInput", "ContactDto", "InvalidJsonError", "ValidationError", "ValidationFailedError"]
  assertEq "contactRouter route count" contactSpec.routes.size 2
  assertEq "listContactsRoute output renderRef"
    (contactSpec.routes[1]!.metadata.outputSchema |>.map AppFrame.SDK.Zod.renderRef)
    (some "z.array(ContactDtoSchema)")

  -- Heterogeneous multi-router composition (Router Unit + Router SdkTestState)
  let combinedRes := do
    let s ← AppFrame.SDK.ApiSpec.empty.addRouter contactRouter
    s.addRouter stateRouter
  let combined ←
    match combinedRes with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"FAIL [multiRouterApiSpec]: unexpected error: {err}"
  assertEq "multi-router route count" combined.routes.size 4
  assertEq "multi-router schema names" combined.registry.names
    #["EmailAddress", "CreateContactInput", "ContactDto", "InvalidJsonError", "ValidationError", "ValidationFailedError", "SearchQueryInput", "SearchBodyInput", "SearchOutput", "InvalidQueryError"]

  let files := combined.emitTs
  assertTrue "emitted schemas defines EmailAddressSchema"
    (files.schemasTs.contains "export const EmailAddressSchema = z.email().brand<\"EmailAddress\">() satisfies z.core.$ZodType<EmailAddress, unknown>;")
  assertTrue "emitted schemas references EmailAddressSchema in CreateContactInputSchema"
    (files.schemasTs.contains "email: EmailAddressSchema,")
  assertTrue "emitted schemas defines SearchOutputSchema"
    (files.schemasTs.contains "export const SearchOutputSchema = z.object({")
  assertTrue "emitted types defines EmailAddress with $brand"
    (files.typesTs.contains "export type EmailAddress = string & $brand<\"EmailAddress\">;")

  -- JSON Schema emission from the same ApiSpec
  let jsonSchemaStr := combined.emitJsonSchema
  assertTrue "emitted JSON Schema has $schema"
    (jsonSchemaStr.contains "\"https://json-schema.org/draft/2020-12/schema\"")
  assertTrue "emitted JSON Schema has EmailAddress def"
    (jsonSchemaStr.contains "\"EmailAddress\"")
  assertTrue "emitted JSON Schema has CreateContactInput ref"
    (jsonSchemaStr.contains "\"#/$defs/EmailAddress\"")

  -- Duplicate operationId across routers is rejected
  let dupRoute := AppFrame.HTTP.Route.ofHandler (S := Unit) "GET" "/dup"
    (fun _ _ => pure (AppFrame.HTTP.Response.text "ok"))
    |>.withOperationId "createContactRoute"
  let dupRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty |>.addRoute dupRoute
  match AppFrame.SDK.ApiSpec.empty.addRouter contactRouter >>= (·.addRouter dupRouter) with
  | .error (.duplicateOperationId opId m1 p1 m2 p2) =>
    assertEq "dup opId" opId "createContactRoute"
    assertEq "dup first" (m1, p1) ("POST", "/contacts")
    assertEq "dup second" (m2, p2) ("GET", "/dup")
  | .error err => throw <| IO.userError s!"FAIL [dup opId]: wrong error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [dup opId]: expected duplicateOperationId error"

  -- Schema name conflict across routers is rejected
  let conflictRoute := AppFrame.HTTP.Route.ofHandler (S := Unit) "POST" "/conflict"
    (fun _ _ => pure (AppFrame.HTTP.Response.text "ok"))
    |>.withOperationId "conflictOp"
    |>.withBodySchema (AppFrame.Schema.SchemaExpr.named "EmailAddress" .int)
  let conflictRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty |>.addRoute conflictRoute
  match AppFrame.SDK.ApiSpec.empty.addRouter contactRouter >>= (·.addRouter conflictRouter) with
  | .error (.schemaConflict (.nameConflict name _ _)) =>
    assertEq "router schema conflict name" name "EmailAddress"
  | .error err => throw <| IO.userError s!"FAIL [router conflict]: wrong error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [router conflict]: expected schemaConflict error"

@[http_error notFound 404,
  http_error alreadyExists 409 "Order already exists",
  http_error unavailable 503]
private inductive OrderError where
  | invalidOrder
  | notFound (orderId : String) (hint : Option String := none)
  | alreadyExists (orderId : String) (contact : AppFrame.Primitives.EmailAddress)
  | unavailable
  deriving Repr, BEq, AppFrame.HTTP.HttpError

@[http_error rateLimited 429]
private inductive RateLimitError where
  | rateLimited (retryAfterSeconds : Nat)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

@[http_error notFound 404]
private inductive CollidingError where
  | notFound
  deriving Repr, BEq, AppFrame.HTTP.HttpError

private structure OrderRequest where
  orderId : String
  deriving AppFrame.Payload

private structure OrderDto where
  orderId : String
  deriving AppFrame.Payload

@[http_route post "/orders/find"]
private def findOrderRoute (req : OrderRequest) : IO (Except OrderError OrderDto) :=
  pure (.ok { orderId := req.orderId })

private structure SdkOptQuery where
  search : Option String := none
  deriving AppFrame.Payload

@[http_route get "/sdk/items", http_query_param query]
private def sdkListItems (query : SdkOptQuery) : Array OrderDto :=
  let _ := query
  #[]

@[http_route get "/sdk/health", http_not_batchable]
private def sdkHealth : String :=
  "ok"

@[test "Error schemas and conflicts."]
public def testErrorSchemasAndConflicts : IO Unit := do
  let rateLimitMw : AppFrame.HTTP.Middleware Unit Unit :=
    AppFrame.HTTP.Middleware.guardAppError fun _ _ => pure (none : Option RateLimitError)
  let route : AppFrame.HTTP.Route Unit _ := findOrderRoute.route
  let guardedRoute := route |>.withMiddleware rateLimitMw

  -- ApiSpec collects error schemas + nested dependencies (EmailAddress, ValidationError)
  let router : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute guardedRoute
  let extracted ←
    match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error err => throw <| IO.userError s!"FAIL [error schemas]: {err}"
  assertEq "error schema registry names" extracted.registry.names
    #["OrderRequest", "OrderDto", "InvalidJsonError", "ValidationError", "ValidationFailedError", "EmailAddress", "OrderError", "RateLimitError"]
  let files := extracted.emitTs
  assertTrue "emitted schemas has OrderErrorSchema"
    (files.schemasTs.contains "export const OrderErrorSchema = z.discriminatedUnion(\"error\", [")
  assertTrue "emitted schemas has EmailAddressSchema ref in OrderErrorSchema"
    (files.schemasTs.contains "contact: EmailAddressSchema,")
  assertTrue "emitted schemas has ValidationFailedErrorSchema"
    (files.schemasTs.contains "export const ValidationFailedErrorSchema = z.object({")

  -- Duplicate error code on the same route is rejected by ApiSpec
  let collidingRoute := route |>.withErrors CollidingError
  let collidingRouter : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty |>.addRoute collidingRoute
  match AppFrame.SDK.ApiSpec.fromRouter collidingRouter with
  | .error (.duplicateErrorCode code method path) =>
    assertEq "dup error code" code "notFound"
    assertEq "dup error route" (method, path) ("POST", "/orders/find")
  | .error err => throw <| IO.userError s!"FAIL [dup error code]: wrong error: {err}"
  | .ok _ => throw <| IO.userError "FAIL [dup error code]: expected duplicateErrorCode error"

@[test "TS SDK emission."]
public def testTsSdkEmission : IO Unit := do
  let rateLimitMw : AppFrame.HTTP.Middleware Unit Unit :=
    AppFrame.HTTP.Middleware.guardAppError fun _ _ => pure (none : Option RateLimitError)
  let guardedOrderRoute := (findOrderRoute.route : AppFrame.HTTP.Route Unit _) |>.withMiddleware rateLimitMw
  let fakeBatchRoute : AppFrame.HTTP.Route Unit Unit := {
    method := "POST"
    path := "/api/batch"
    middleware := AppFrame.HTTP.Middleware.id
    handle := fun _ _ => pure (AppFrame.HTTP.Response.text "ok")
    metadata := { operationId := some "batch", batchable := false, transactional := false }
  }
  let permMw : AppFrame.HTTP.Middleware Unit Unit :=
    (AppFrame.HTTP.Middleware.id (S := Unit)).withMeta fun m =>
      { m with
        requireAuth := true
        permissions := ["invoice:query"]
        tenantPermissions := ["invoice:query", "weird*/perm"] }
  let permissiveListRoute := sdkListItems.route |>.withMiddleware permMw
  let router : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute guardedOrderRoute
    |>.addRoute permissiveListRoute
    |>.addRoute sdkHealth.route
    |>.addRoute fakeBatchRoute

  let files ←
    match AppFrame.SDK.emitTs router with
    | .ok f => pure f
    | .error err => throw <| IO.userError s!"FAIL [emitTs]: {err}"

  let ops := files.operationsTs
  assertTrue "excludes batch operationId" (!(ops.contains "export function batch("))
  assertTrue "imports OrderErrorSchema from schemas"
    (ops.contains "import {\n  InvalidJsonErrorSchema,")
  assertTrue "imports OrderErrorSchema" (ops.contains "  OrderErrorSchema,")
  assertTrue "imports OrderError type from types"
    (ops.contains "} from \"./types.ts\";")
  assertTrue "imports OrderError" (ops.contains "  OrderError,")
  assertTrue "does not import transitive EmailAddress" (!(ops.contains "EmailAddress"))
  assertTrue "imports encodeQueryParams" (ops.contains "  encodeQueryParams,")
  assertTrue "imports z for array/string output" (ops.contains "import { z } from \"zod\";")
  assertTrue "body route signature"
    (ops.contains "export function findOrderRoute(\n  body: OrderRequest,\n  options?: OperationOptions,\n): HttpOperation<OrderDto, InvalidJsonError | ValidationFailedError | OrderError | RateLimitError, true, false>")
  assertTrue "body route bodySchema" (ops.contains "    bodySchema: OrderRequestSchema,")
  assertTrue "body route errors array"
    (ops.contains "    errors: [InvalidJsonErrorSchema, ValidationFailedErrorSchema, OrderErrorSchema, RateLimitErrorSchema],")
  assertTrue "local array response schema"
    (ops.contains "const sdkListItemsResponseSchema = z.array(OrderDtoSchema);")
  assertTrue "optional query route signature"
    (ops.contains "export function sdkListItems(\n  query?: SdkOptQuery,\n  options?: OperationOptions,\n): HttpOperation<OrderDto[], InvalidQueryError | ValidationFailedError, true, false>")
  assertTrue "optional query encoding"
    (ops.contains "    query: encodeQueryParams(query, SdkOptQuerySchema),")
  assertTrue "array response schema ref"
    (ops.contains "    responseSchema: sdkListItemsResponseSchema,")
  assertTrue "local string response schema"
    (ops.contains "const sdkHealthResponseSchema = z.string();")
  assertTrue "non-batchable route signature"
    (ops.contains "export function sdkHealth(options?: OperationOptions): HttpOperation<string, never, false, false>")
  assertTrue "non-batchable flag" (ops.contains "    batchable: false,")
  assertTrue "operation jsdoc documents auth and permissions"
    (ops.contains "/**\n * `GET /sdk/items`\n *\n * Requires authentication (`401` when unauthenticated).\n * Global permissions: `invoice:query`.\n * Tenant permissions: `invoice:query`, `weird*\\/perm` (held globally or in every owner tenant).\n */\nexport function sdkListItems")
  assertTrue "jsdoc escape keeps comment closed"
    (!(ops.contains "`weird*/perm`"))
  assertTrue "permission descriptor fields"
    (ops.contains "    requireAuth: true,\n    permissions: [\"invoice:query\"],\n    tenantPermissions: [\"invoice:query\", \"weird*/perm\"],")
  assertTrue "public route jsdoc has no permission section"
    (ops.contains "/**\n * `GET /sdk/health`\n */\nexport function sdkHealth")
  assertTrue "index exports types" (files.indexTs.contains "export * from \"./types.ts\";")
  assertTrue "index exports schemas" (files.indexTs.contains "export * from \"./schemas.ts\";")
  assertTrue "index exports operations" (files.indexTs.contains "export * from \"./operations.ts\";")

@[test "TS SDK Queryable extension permission emission."]
public def testQueryableSdkPermissionEmission : IO Unit := do
  let entity : AppFrame.Repository.Queryable.QueryEntitySpec := {
    entityName := "SdkItem"
    fields := #[{ name := "id", scalarSchema := .string }]
  }
  let queryRoute : AppFrame.HTTP.Route Unit Unit := {
    method := "GET"
    path := "/sdk/query-items"
    middleware := AppFrame.HTTP.Middleware.id
    handle := fun _ _ => pure (AppFrame.HTTP.Response.text "[]")
    metadata := {
      operationId := some "sdkItemQuery"
      requireAuth := true
      tenantPermissions := ["sdk_item:query"]
      queryRoute := some { rootEntity := "SdkItem", entities := #[entity] }
    }
  }
  let router : AppFrame.HTTP.Router Unit := AppFrame.HTTP.Router.empty
    |>.addRoute queryRoute
  let files ←
    match AppFrame.SDK.emitTs router
        (extensions := #[AppFrame.Repository.Queryable.SDK.queryTsExtension]) with
    | .ok f => pure f
    | .error err => throw <| IO.userError s!"FAIL [emitTs queryable]: {err}"
  let ops := files.operationsTs
  assertTrue "queryable types defines SdkItemFields"
    (files.typesTs.contains "export type SdkItemFields = {\n  id: string;\n};")
  assertTrue "queryable types imports SelectedFields"
    (files.typesTs.contains "import type {\n  SelectedFields,\n} from \"../operations.ts\";")
  assertTrue "queryable schemas checks FieldSchemas<SdkItemFields>"
    (files.schemasTs.contains "} as const satisfies FieldSchemas<SdkItemFields>;")
  assertTrue "queryable route jsdoc attaches to generic function"
    (ops.contains "/**\n * `GET /sdk/query-items`\n *\n * Requires authentication (`401` when unauthenticated).\n * Tenant permissions: `sdk_item:query` (held globally or in every owner tenant).\n */\nexport function sdkItemQuery<")
  assertTrue "queryable route emits permission descriptor fields"
    (ops.contains "    requireAuth: true,\n    tenantPermissions: [\"sdk_item:query\"],")

end AppFrameTests.SDK.TypeScript
