# HTTP

`AppFrame.HTTP` ([AppFrame/HTTP.lean](../AppFrame/HTTP.lean)) wraps `hyper` so route handlers can be written as plain Lean functions that declare only the dependencies and inputs they need—without coupling to a concrete `AppState` type. If a handler asks for a dependency that `AppState` does not provide, `Router.addRoute` fails at compile time.

## How Request Extraction Works (`FromRequest`, `FromRequestBody`, `FromRequestQuery`)

Every parameter of a typed route is resolved by one of three scoped CPS typeclasses in [HTTP/Core.lean](../AppFrame/HTTP/Core.lean):

```lean
withExtracted : S → Request → (α → IO Response) → IO Response
```

Using continuation-passing style instead of returning `Except Response α` serves two purposes: custom `FromRequest` extractors can bracket scoped resources (`try`/`finally`) around the handler call, and extractors can short-circuit early with `400`, `401`, or `422` without invoking the handler.

- **`FromRequest S α`** provides `Request` and bridges any `[AppFrame.State.FromState S α]` (such as `SQLx.Db`, config structs, or `WithCtx` middleware values).
- **`FromRequestBody S α`** defaults (at `low` priority) to decoding `req.body` with `Lean.FromJson α` and validating via `AppFrame.Validation.Validatable α`.
- **`FromRequestQuery S α`** defaults (at `low` priority) to decoding `req.queryParams` with `FromQuery α` and validating via `Validatable α`.

Both `FromRequestBody` and `FromRequestQuery` delegate to `FromRequest` at `default` priority, so `Request` and `AppState` dependencies work seamlessly alongside JSON body or query parameters on any route.

## Defining Routes with `@[http_route ...]`

Annotating a Lean function with `@[http_route (json|text)? <method> "/path"]` ([HTTP/Attributes.lean](../AppFrame/HTTP/Attributes.lean)) generates `<decl>.route` and `<decl>.handler`:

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

@[http_route get "/search", http_query_param query]
def search (query : SearchQuery) : String :=
  s!"Searching for {query.q}"
```

- **`json` (default)** returns `Response.json` for `α` or `IO α` (`[Lean.ToJson α]`) and resolves parameters via `FromRequestBody` unless marked with `@[http_query_param <param>]`.
- **`text`** returns `Response.text` for `String` or `IO String` and resolves parameters via `FromRequest` unless marked with `@[http_query_param <param>]` or `@[http_body_param <param>]`.
- Invalid JSON returns `400` (`{"error": "invalidJson", ...}`), invalid query parameters return `400` (`{"error": "invalidQuery", ...}`), and failed `Validatable` checks return `422` (`{"error": "validationFailed", "details": [...]}`). See [error-handling.md](error-handling.md) for typed domain errors and `RouteMeta.errors` accumulation.

If you prefer not to use attributes, `Route.json` and `Route.text` ([HTTP/Route.lean](../AppFrame/HTTP/Route.lean)) provide the same typed extraction in plain Lean using `HTTP.Query α` and `HTTP.Body α` parameter wrappers.

## Route Lifecycle, Typed Middlewares, `Router`, and `Endpoint`

The HTTP layer separates **route composition** (`Route` and `Router`) from **serving** (`Endpoint` and `Server`):

- **`Route SOut SIn`** ([HTTP/Route.lean](../AppFrame/HTTP/Route.lean)) has an open splice point between two pieces:
  - `middleware : Middleware SOut SIn` — starts as the state-enriching validation middleware `Middleware S (WithCtx (Validated I) S)` (wrapping `I` in `Validated I` so it never shadows fields in `S`), and `withMiddleware` wraps outer middlewares before validation.
  - `handle : Handler SIn` — runs with the validated input in `SIn`, and `withAfterValidation` wraps inner middlewares around `handle` after validation (e.g. `@[tenant_permission]` or response wrappers inspecting `Validated I`).
  - `Route.toHandler` is simply `route.middleware route.handle`.
- **`Router S`** ([HTTP/Router.lean](../AppFrame/HTTP/Router.lean)) groups sealed routes (`Route S S`), applies group-wide middlewares via `Router.use` and state-enriching middleware scopes via `Router.scope`, and hosts `Router.withBatching`.
- **`Endpoint S`** and **`Server S`** ([HTTP/Core.lean](../AppFrame/HTTP/Core.lean)) form the minimal serving layer: an `Endpoint S` carries only `method`, `path`, and `handler : Handler S`. Lower routes via `Route.toEndpoint` or `Router.toEndpoints` and pass them to `Server.addEndpoint` / `Server.addEndpoints` before calling `server.serve`.

Because `Middleware SOut SIn` can change the state type, middlewares can enrich `S` with per-request values via `AppFrame.State.WithCtx E S` ([State/Core.lean](../AppFrame/State/Core.lean)) without recomputing them downstream. `WithCtx E S` provides `FromState (WithCtx E S) E` and `SetState (WithCtx E S) E` at high priority while delegating all other `FromState` and `SetState` dependencies to `S`.

Compose middlewares left-to-right with `Middleware.andThen`, mount route groups with `Router.scope`, and lower to `Server`:

```lean
let stack := withRequestId |>.andThen UserService.Permissions.authenticate
let router := HTTP.Router.empty
  |>.addRoute health.route
  |>.scope stack (HTTP.Router.empty |>.addRoute me.route)
let server := HTTP.Server.withState appState
  |>.addEndpoints router.toEndpoints
```

Non-enriching middlewares (logging, response headers, guards via `Middleware.guard`) use `Middleware S S` and can also be applied across a `Router` with `.use`.

External modules like `AppFrame.UserService.Permissions` or `AppFrame.Batching` extend `@[http_route]` via `HTTP.registerRouteGuard` and `HTTP.registerTransactionalCheck` without `HTTP` depending on auth or SQLx.

## Customizing Query/Body Parsing and Caveats

- The default `FromQuery α` instance ([HTTP/Query.lean](../AppFrame/HTTP/Query.lean)) turns each `(k, v)` pair into `(k, Lean.Json.str v)` and runs `Lean.FromJson α`. That works directly for `String` and `Option String` fields, but non-string fields (`Nat`, `Bool`) need a custom `FromQuery` or `FromRequestQuery` instance on that struct to override the `low`-priority default.
- Low-level helpers on `Request` (`req.header`, `req.queryParam`, `req.queryParams`, `req.queryJson`, `req.json`) are available whenever a handler takes `req : HTTP.Request` directly.

## Runnable Examples

- `lake exe example-http-minimal` ([ExampleHttpMinimal/Main.lean](../ExampleHttpMinimal/Main.lean)) — stateless `Server.new`, `text`/`json` routes, query/body params, `Route.json`, and `Endpoint.getPure`.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — `Server.withState` injecting `SQLx.Db`.
- See [permissions.md](permissions.md) for route guards and [transactional-batching.md](transactional-batching.md) for `POST /api/batch`.
