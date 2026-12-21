# API Routing and HTTP

`AppFrame.Api` ([AppFrame/Api.lean](../AppFrame/Api.lean)) provides transport-agnostic route composition, middleware, typed error handling, and CPS request extraction. `AppFrame.HTTP` ([AppFrame/HTTP.lean](../AppFrame/HTTP.lean)) wraps `hyper` as a thin HTTP wire adapter on top of `AppFrame.Api` (`fromHttpRequest`, `toHttpResponse`, `toHttpEndpoints`), so route handlers can be written as plain Lean functions that declare only the dependencies and inputs they need—without coupling to a concrete `AppState` type or HTTP transport. If a handler asks for a dependency that `AppState` does not provide, `Api.Router.addRoute` fails at compile time.

## How Request Extraction Works (`FromRequest`, `FromRequestBody`, `FromRequestQuery`)

Every parameter of a typed route is resolved by one of three scoped CPS typeclasses in [Api/Core.lean](../AppFrame/Api/Core.lean):

```lean
withExtracted : S → Api.Request → (α → IO Api.Response) → IO Api.Response
```

Using continuation-passing style instead of returning `Except Api.Response α` serves two purposes: custom `FromRequest` extractors can bracket scoped resources (`try`/`finally`) around the handler call, and extractors can short-circuit early with `400`, `401`, or `422` without invoking the handler.

- **`FromRequest S α`** provides `Api.Request` (and `HTTP.Request` when invoked over HTTP, returning `400 httpContextRequired` if called without HTTP context) and bridges any `[AppFrame.State.FromState S α]` (such as `AppFrame.Db`, config structs, or `WithCtx` middleware values).
- **`FromRequestBody S α`** defaults (at `low` priority) to decoding `req.body` (`Api.BodyContent`) with `Lean.FromJson α` and validating via `AppFrame.Validation.Validatable α`.
- **`FromRequestQuery S α`** defaults (at `low` priority) to decoding `req.query` with `FromQuery α` and validating via `Validatable α`.

Both `FromRequestBody` and `FromRequestQuery` delegate to `FromRequest` at `default` priority, so `Api.Request` and `AppState` dependencies work seamlessly alongside JSON body or query parameters on any route.

## Defining Routes with `@[api_route ...]` and `@[http_route ...]`

- **`@[api_route (json|text)?]`** ([Api/Attributes.lean](../AppFrame/Api/Attributes.lean)) derives a transport-agnostic `<decl>.route` (`http? := none`) and `<decl>.handler` with `operationId` defaulting to the declaration's short name (override with `@[operation_id "..."]`).
- **`@[http_route (json|text)? <method> "/path"]`** ([HTTP/Attributes.lean](../AppFrame/HTTP/Attributes.lean)) is sugar that derives `<decl>.route` with `http? := some { method, path }` and `<decl>.handler`.

```lean
structure CreateInput where
  id : String
  content : String
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields

structure SearchQuery where
  q : String
  tag : Option String := none
  deriving Lean.FromJson, AppFrame.Validation.ValidateFields

@[http_route text get "/hello-world"]
def helloWorld : String :=
  "Hello, world!"

@[http_route post "/create-something"]
def createSomething (input : CreateInput) : String :=
  "Created: " ++ input.id ++ " (" ++ input.content ++ ")"

@[http_route get "/search", query_param query]
def search (query : SearchQuery) : String :=
  s!"Searching for {query.q}"
```

- **`json` (default)** returns `Api.Response.json` for `α` or `IO α` (`[Lean.ToJson α]`) and resolves parameters via `FromRequestBody` unless marked with `@[query_param <param>]`.
- **`text`** returns `Api.Response.text` for `String` or `IO String` and resolves parameters via `FromRequest` unless marked with `@[query_param <param>]` or `@[body_param <param>]`.
- Invalid JSON returns `400` (`{"error": "invalidJson", ...}`), invalid query parameters return `400` (`{"error": "invalidQuery", ...}`), and failed `Validatable` checks return `422` (`{"error": "validationFailed", "details": [...]}`). See [error-handling.md](error-handling.md) for typed domain errors and `RouteMeta.errors` accumulation.

If you prefer not to use attributes, `Api.Route.json` and `Api.Route.text` ([Api/Route.lean](../AppFrame/Api/Route.lean)) provide the same typed extraction in plain Lean using `Api.Query α` and `Api.Body α` parameter wrappers.

## Route Lifecycle, Typed Middlewares, `Api.Router`, and `HTTP.Endpoint`

The framework separates **transport-agnostic route composition** (`Api.Route` and `Api.Router`) from **HTTP serving** (`HTTP.Endpoint` and `HTTP.Server`):

- **`Api.Route SOut SIn`** ([Api/Route.lean](../AppFrame/Api/Route.lean)) has a required `operationId : String`, an optional `http? : Option HttpBinding` (attached via `Route.withHttp` or `@[http_route]`), and an open splice point between two pieces:
  - `middleware : Api.Middleware SOut SIn` — starts as the state-enriching validation middleware `Middleware S (WithCtx (Validated I) S)` (wrapping `I` in `Validated I` so it never shadows fields in `S`), and `withMiddleware` wraps outer middlewares before validation.
  - `handle : Api.Handler SIn` — runs with the validated input in `SIn`, and `withAfterValidation` wraps inner middlewares around `handle` after validation (e.g. `@[tenant_permission]` or response wrappers inspecting `Validated I`).
  - `Route.toHandler` is simply `route.middleware.apply route.handle`.
- **`Api.Router S`** ([Api/Router.lean](../AppFrame/Api/Router.lean)) groups sealed routes (`Route S S`), applies group-wide middlewares via `Router.use` and state-enriching middleware scopes via `Router.scope`, and hosts `Router.withBatching`.
- **`HTTP.Endpoint S`** and **`HTTP.Server S`** ([HTTP/Core.lean](../AppFrame/HTTP/Core.lean), [HTTP/Adapter.lean](../AppFrame/HTTP/Adapter.lean)) form the minimal HTTP serving layer: an `Endpoint S` carries only `method`, `path`, and `handler : HTTP.Handler S`. Lower HTTP-bound routes via `Route.toHttpEndpoint?` or `Router.toHttpEndpoints` (routes with `http? := none` are skipped) and pass them to `Server.addEndpoint` / `Server.addEndpoints` before calling `server.serve`.

Because `Middleware SOut SIn` can change the state type, middlewares can enrich `S` with per-request values via `AppFrame.State.WithCtx E S` ([State/Core.lean](../AppFrame/State/Core.lean)) without recomputing them downstream. `WithCtx E S` provides `FromState (WithCtx E S) E` and `SetState (WithCtx E S) E` at high priority while delegating all other `FromState` and `SetState` dependencies to `S`.

Compose middlewares left-to-right with `Middleware.andThen`, mount route groups with `Router.scope`, and lower to `HTTP.Server`:

```lean
let stack := withRequestId |>.andThen UserService.Permissions.authenticate
let router := Api.Router.empty
  |>.addRoute health.route
  |>.scope stack (Api.Router.empty |>.addRoute me.route)
let server := HTTP.Server.withState appState
  |>.addEndpoints router.toHttpEndpoints
```

Non-enriching middlewares (logging, response headers, guards via `Middleware.guard`) use `Middleware S S` and can also be applied across a `Router` with `.use`.

External modules like `AppFrame.UserService.Permissions` or `AppFrame.Batching` extend `@[api_route]` / `@[http_route]` via `Api.registerRouteGuard` and `Api.registerTransactionalCheck` without `Api` depending on auth or SQLx.

## Customizing Query/Body Parsing and Caveats

- The default `FromQuery α` instance ([Api/Query.lean](../AppFrame/Api/Query.lean)) turns each `(k, v)` pair into `(k, Lean.Json.str v)` and runs `Lean.FromJson α`. That works directly for `String` and `Option String` fields, but non-string fields (`Nat`, `Bool`) need a custom `FromQuery` or `FromRequestQuery` instance on that struct to override the `low`-priority default.
- Helpers on `Api.Request` (`req.meta`, `req.queryParam`, `req.queryJson`, `req.json`) are available across all transports, while `HTTP.Request` (`req.header`, `req.queryParams`, etc.) is available when a handler requests `HTTP.Request` explicitly.

## Runnable Examples

- `lake exe example-http-minimal` ([ExampleHttpMinimal/Main.lean](../ExampleHttpMinimal/Main.lean)) — stateless `Server.new`, `text`/`json` routes, query/body params, `Route.json`, and `Endpoint.getPure`.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — `Server.withState` injecting `AppFrame.Db`.
- See [permissions.md](permissions.md) for route guards and [transactional-batching.md](transactional-batching.md) for `POST /api/batch`.
