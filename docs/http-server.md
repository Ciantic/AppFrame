# HTTP

`AppFrame.HTTP` ([AppFrame/HTTP.lean](../AppFrame/HTTP.lean)) wraps Axum so route handlers can be written as plain Lean functions that declare only the dependencies and inputs they need—without coupling to a concrete `AppState` type. If a handler asks for a dependency that `AppState` does not provide, `Server.addRoute` fails at compile time.

## How Request Extraction Works (`FromRequest`, `FromRequestBody`, `FromRequestQuery`)

Every parameter of a typed route is resolved by one of three scoped CPS typeclasses in [HTTP/Core.lean](../AppFrame/HTTP/Core.lean):

```lean
withExtracted : S → Request → (α → IO Response) → IO Response
```

Using continuation-passing style instead of returning `Except Response α` serves two purposes: scoped resources from `AppFrame.State.WithState S α` stay alive for the duration of the handler, and extractors can short-circuit early with `400`, `401`, or `422` without invoking the handler.

- **`FromRequest S α`** provides `Request` and bridges any `[AppFrame.State.WithState S α]` (such as `SQLx.Pool`, `SQLx.TxNestable`, or config structs).
- **`FromRequestBody S α`** defaults (at `low` priority) to decoding `req.body` with `Lean.FromJson α` and validating via `AppFrame.Validation.Validatable α`.
- **`FromRequestQuery S α`** defaults (at `low` priority) to decoding `req.queryParams` with `FromQuery α` and validating via `Validatable α`.

Both `FromRequestBody` and `FromRequestQuery` delegate to `FromRequest` at `default` priority, so `Request` and `AppState` dependencies work seamlessly alongside JSON body or query parameters on any route.

## Defining Routes with `@[http_route ...]`

Annotating a Lean function with `@[http_route (json|text)? <method> "/path"]` ([HTTP/Attributes.lean](../AppFrame/HTTP/Attributes.lean)) generates `<decl>.routeExt`, `<decl>.handler`, and `<decl>.route`:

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
- Invalid JSON returns `400` (`{"error": "invalid_json", ...}`), invalid query parameters return `400` (`{"error": "invalid_query", ...}`), and failed `Validatable` checks return `422` (`{"error": "validation_failed", "details": [...]}`).

If you prefer not to use attributes, `RouteExt.json` and `RouteExt.text` ([HTTP/RouteExt.lean](../AppFrame/HTTP/RouteExt.lean)) provide the same typed extraction in plain Lean using `HTTP.Query α` and `HTTP.Body α` parameter wrappers.

## Route Lifecycle, Typed Middlewares, and Decoupled Guards (`RouteExt`)

Under the hood, every typed route compiles to a `RouteExt SOut SIn` ([HTTP/RouteExt.lean](../AppFrame/HTTP/RouteExt.lean)) with an open splice point between two pieces:

- `middleware : Middleware SOut SIn` — starts as the state-enriching validation middleware `Middleware S (WithCtx (Validated I) S)` (wrapping `I` in `Validated I` so it never shadows fields in `S`), and `withMiddleware` wraps outer middlewares before validation.
- `handle : Handler SIn` — runs with the validated input in `SIn`, and `withAfterValidation` wraps inner middlewares around `handle` after validation (e.g. `@[tenant_permission]` or response wrappers inspecting `Validated I`).

`RouteExt.toHandler` is simply `route.middleware route.handle`.

Because `Middleware SOut SIn` can change the state type, middlewares can enrich `S` with per-request values via `AppFrame.State.WithCtx E S` ([State/Core.lean](../AppFrame/State/Core.lean)) without recomputing them downstream. `WithCtx E S` provides `FromState (WithCtx E S) E` at high priority while delegating all other `FromState`, `WithState`, and `WithTxState` dependencies to `S`.

Compose middlewares left-to-right with `Middleware.andThen`, and mount route groups with `Router` and `Server.scope`:

```lean
let stack := withRequestId |>.andThen UserService.Permissions.authenticate
let server := HTTP.Server.withState appState
  |>.addRoute health.route
  |>.scope stack (HTTP.Router.empty |>.addRoute me.route)
```

Non-enriching middlewares (logging, response headers, guards via `Middleware.guard`) use `Middleware S S` and can also be applied across a `Server` or `Router` with `.use`.

External modules like `AppFrame.UserService.Permissions` or `AppFrame.Batching` extend `@[http_route]` via `HTTP.registerRouteGuard` and `HTTP.registerTransactionalCheck` without `HTTP` depending on auth or SQLx.

## Customizing Query/Body Parsing and Caveats

- The default `FromQuery α` instance ([HTTP/Query.lean](../AppFrame/HTTP/Query.lean)) turns each `(k, v)` pair into `(k, Lean.Json.str v)` and runs `Lean.FromJson α`. That works directly for `String` and `Option String` fields, but non-string fields (`Nat`, `Bool`) need a custom `FromQuery` or `FromRequestQuery` instance on that struct to override the `low`-priority default.
- Low-level helpers on `Request` (`req.header`, `req.queryParam`, `req.queryParams`, `req.queryJson`, `req.json`) are available whenever a handler takes `req : HTTP.Request` directly.

## Runnable Examples

- `lake exe example-http-minimal` ([ExampleHttpMinimal/Main.lean](../ExampleHttpMinimal/Main.lean)) — stateless `Server.new`, `text`/`json` routes, query/body params, `RouteExt.json`, and `getPure`.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — `Server.withState` injecting `SQLx.Pool` and `SQLx.TxNestable`.
- See [permissions.md](permissions.md) for route guards and [transactional-batching.md](transactional-batching.md) for `POST /api/batch`.
