# HTTPServer

`AppFrame.Runner.HTTPServer` ([AppFrame/Runner/HTTPServer.lean](../AppFrame/Runner/HTTPServer.lean)) wraps Axum so route handlers can be written as plain Lean functions that declare only the dependencies and inputs they need—without coupling to a concrete `AppState` type. If a handler asks for a dependency that `AppState` does not provide, `Server.addRoute` fails at compile time.

## How Request Extraction Works (`FromRequest`, `FromRequestBody`, `FromRequestQuery`)

Every parameter of a typed route is resolved by one of three scoped CPS typeclasses in [HTTPServer/Core.lean](../AppFrame/Runner/HTTPServer/Core.lean):

```lean
withExtracted : S → Request → (α → IO Response) → IO Response
```

Using continuation-passing style instead of returning `Except Response α` serves two purposes: scoped resources from `AppFrame.Runner.State.WithState S α` stay alive for the duration of the handler, and extractors can short-circuit early with `400`, `401`, or `422` without invoking the handler.

- **`FromRequest S α`** provides `Request` and bridges any `[AppFrame.Runner.State.WithState S α]` (such as `SQLx.Pool`, `SQLx.TxNestable`, or config structs).
- **`FromRequestBody S α`** defaults (at `low` priority) to decoding `req.body` with `Lean.FromJson α` and validating via `AppFrame.Validation.Validatable α`.
- **`FromRequestQuery S α`** defaults (at `low` priority) to decoding `req.queryParams` with `FromQuery α` and validating via `Validatable α`.

Both `FromRequestBody` and `FromRequestQuery` delegate to `FromRequest` at `default` priority, so `Request` and `AppState` dependencies work seamlessly alongside JSON body or query parameters on any route.

## Defining Routes with `@[http_route ...]`

Annotating a Lean function with `@[http_route (json|text)? <method> "/path"]` ([HTTPServer/Attributes.lean](../AppFrame/Runner/HTTPServer/Attributes.lean)) generates `<decl>.routeExt`, `<decl>.handler`, and `<decl>.route`:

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

If you prefer not to use attributes, `RouteExt.json` and `RouteExt.text` ([HTTPServer/RouteExt.lean](../AppFrame/Runner/HTTPServer/RouteExt.lean)) provide the same typed extraction in plain Lean using `HTTPServer.Query α` and `HTTPServer.Body α` parameter wrappers.

## Route Lifecycle and Decoupled Guards (`RouteExt`)

Under the hood, every typed route compiles to a four-stage `RouteExt S I` pipeline:

1. `beforeValidation` — runs before body/query parsing (e.g. `@[global_permission]`).
2. `validate` — extracts and validates `I` in CPS.
3. `afterValidation` — runs with the validated `I` (e.g. `@[tenant_permission]`).
4. `handle` — executes the handler and produces the `Response`.

External modules like `AppFrame.UserService.Permissions` or `AppFrame.Runner.Batching` extend `@[http_route]` via `HTTPServer.registerRouteGuard` and `HTTPServer.registerTransactionalCheck` without `HTTPServer` depending on auth or SQLx.

## Customizing Query/Body Parsing and Caveats

- The default `FromQuery α` instance ([HTTPServer/Query.lean](../AppFrame/Runner/HTTPServer/Query.lean)) turns each `(k, v)` pair into `(k, Lean.Json.str v)` and runs `Lean.FromJson α`. That works directly for `String` and `Option String` fields, but non-string fields (`Nat`, `Bool`) need a custom `FromQuery` or `FromRequestQuery` instance on that struct to override the `low`-priority default.
- Low-level helpers on `Request` (`req.header`, `req.queryParam`, `req.queryParams`, `req.queryJson`, `req.json`) are available whenever a handler takes `req : HTTPServer.Request` directly.

## Runnable Examples

- `lake exe example-http-minimal` ([ExampleHttpMinimal/Main.lean](../ExampleHttpMinimal/Main.lean)) — stateless `Server.new`, `text`/`json` routes, query/body params, `RouteExt.json`, and `getPure`.
- `lake exe example-http-and-db` ([ExampleHttpAndDb/Main.lean](../ExampleHttpAndDb/Main.lean)) — `Server.withState` injecting `SQLx.Pool` and `SQLx.TxNestable`.
- See [permissions.md](permissions.md) for route guards and [transactional-batching.md](transactional-batching.md) for `POST /api/batch`.
