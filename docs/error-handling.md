# Typed API Error Handling

Application handlers frequently need to return expected business failures—such as a missing record, a conflict, or a rate limit—with both a typed Lean representation and a predictable JSON error response (plus an HTTP status hint when served over HTTP) that a TypeScript SDK can discriminate safely.

`AppFrame.Api` solves this by pairing an `inductive` error type with two pieces of information in `ApiError` ([AppFrame/Api/Error.lean](../AppFrame/Api/Error.lean)):

1. **Runtime conversion (`toResponse`)** — turns a value of `ε` into an `Api.Response` (`{"error": "<arm>", ...fields, ("message": "...")?}` with `ok := false` and `http?` status hint).
2. **Static route metadata (`errorSpecs`)** — exposes the named schema (`AppFrame.Schema.SchemaExpr`) and `(code, status)` variants of `ε` at route-construction time, without needing a runtime value.

Because every error source—handler return types, parameter extractors, and middlewares—contributes its `RouteErrorSpec`s into `RouteMeta.errors`, `ApiSpec` ([AppFrame/SDK/Spec.lean](../AppFrame/SDK/Spec.lean)) automatically collects and deduplicates every error schema (and its nested dependencies) across an application's routers.

## Defining Domain Errors

Define an `inductive` type and derive `Api.ApiError`. Constructor names are used verbatim as the `"error"` discriminator on the wire. Use `@[api_error <arm> <status> ("<message>")?]` on the `inductive` to override the default HTTP status hint (`400`) or attach a static `"message"`:

```lean
@[api_error notFound 404,
  api_error alreadyExists 409 "An order with this ID already exists",
  api_error unavailable 503]
public inductive OrderError where
  | invalidOrder
  | notFound (orderId : String) (hint : Option String := none)
  | alreadyExists (orderId : String)
  | unavailable
  deriving Repr, BEq, Api.ApiError
```

What `deriving Api.ApiError` generates (at `low` priority, so a manual `ApiError` instance always overrides it):

- **Default status**: arms without `@[api_error ...]` default to `400` and no `"message"`.
- **Verbatim arm codes**: `invalidOrder` serializes as `{"error":"invalidOrder"}` (`400`), `unavailable` as `{"error":"unavailable"}` (`503`).
- **Typed payloads**: named constructor fields are serialized into the JSON object and included in the derived Zod schema (for example `notFound "ord-1" none` → `{"error":"notFound","orderId":"ord-1"}`; `Option` fields are omitted when `none`, matching `z.exactOptional(...)`).
- **Static messages**: `alreadyExists "ord-1"` → `{"error":"alreadyExists","orderId":"ord-1","message":"An order with this ID already exists"}` (`409`).
- **Named Zod schema**: wrapped in `.named "OrderError"` as a `z.discriminatedUnion("error", [...])` (or a single `z.object(...)` for single-arm inductives) so `SchemaRegistry` emits `OrderErrorSchema` once and references it across routes.

## Returning Typed Errors from Handlers

Handlers simply return `Except ε α` or `IO (Except ε α)`:

```lean
@[http_route post "/api/orders"]
private def createOrder (input : CreateOrderInput) : IO (Except OrderError OrderDto) := do
  if input.orderId.isEmpty then
    return .error .invalidOrder
  if input.orderId == "existing" then
    return .error (.alreadyExists input.orderId)
  return .ok { orderId := input.orderId, status := "created" }
```

`IntoResponse` converts `.ok val` into a `200` JSON response (setting `outputSchema`) and `.error err` via `ApiError.toResponse`, while recording `ApiError.errorSpecs ε` on `RouteMeta.errors`.

To return errors from two separate error types without defining a wrapper enum, compose them with `Sum` (`E1 ⊕ E2`):

```lean
@[http_route post "/api/orders/sum"]
private def sumRoute (input : CreateOrderInput) :
    Except (OrderError ⊕ RateLimitError) OrderDto := ...
```

`ApiError (E1 ⊕ E2)` forwards `toResponse` and concatenates both error specs onto `RouteMeta.errors`.

## Accumulating Errors Across Extractors and Middlewares

Expected failures do not come only from handler bodies—request decoding, validation, authentication, permissions, and custom middlewares can all short-circuit before the handler runs. All of them accumulate into the same `RouteMeta.errors` array (deduplicated):

- **Framework extractors**:
  - `FromRequestBody` (`withValidatedJsonBody`) records `InvalidJsonError` (`400`, `invalidJson`) and `ValidationFailedError` (`422`, `validationFailed`).
  - `FromRequestQuery` (`withValidatedQueryInput`) records `InvalidQueryError` (`400`, `invalidQuery`) and `ValidationFailedError` (`422`, `validationFailed`).
- **Permissions** ([AppFrame/UserService/Permissions/Api.lean](../AppFrame/UserService/Permissions/Api.lean)):
  - `authenticate` records `UnauthorizedError` (`401`, `unauthorized`).
  - `requirePerm`, `requirePerms`, `afterTenantPerm`, `Require`, `RequireAll`, `TenantAuthorized`, and `TenantAuthorizedAll` record `ForbiddenError` (`403`, `forbidden`).
- **Custom middlewares**:
  - `Middleware.guardAppError` lifts `S → Request → IO (Option ε)` and records `ε`.
  - `Middleware.provideAppError` lifts `S → Request → IO (Except ε α)` into a state-enriching middleware and records `ε`.
  - `Middleware.withErrors ε` and `Route.withErrors ε` attach `ApiError.errorSpecs ε` explicitly when wrapping custom logic.

## Schema Registry & Route Validation

When you call `SDK.ApiSpec.fromRouter router` or `ApiSpec.addRouter`:

1. Every `err.schema` in `RouteMeta.errors` is registered into `SchemaRegistry` in post-order—so nested types inside error payloads (such as `ValidationError` or domain primitives like `EmailAddress`) are automatically emitted before the error schema that references them.
2. `ApiSpec.addRouteSpec` checks that no two distinct error specs on the same route share an error `code`; if they do, it fails with `ApiSpecError.duplicateErrorCode` so a generated TypeScript client can safely form a discriminated union on `"error"` per route.

See [ExampleHttpErrorHandling/Main.lean](../ExampleHttpErrorHandling/Main.lean) (`lake exe example-http-error-handling --emit-zod`) for a runnable end-to-end example.

## Practical Caveats

- **Named fields required**: just like `AppFrame.Payload` / `JsonTagged`, `deriving ApiError` rejects unnamed positional fields and dependent fields on non-nullary constructors.
- **Reserved field names**: no constructor field may be named `error`; a field named `message` is allowed unless the same arm also specifies a static message in `@[api_error ...]`.
- **Dynamic messages**: if an arm needs a value-formatted `"message"` without exposing raw constructor fields on the wire, write a manual `ApiError` instance (it automatically overrides the `low`-priority derived instance).
- **Unexpected failures**: thrown `IO` errors remain reserved for unexpected infrastructure or programming failures, not `Except`.
