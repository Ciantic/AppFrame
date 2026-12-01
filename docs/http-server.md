# HTTPServer

`AppFrame.Runner.HTTPServer` provides a typed, Tokio-backed HTTP server with scoped dependency injection (`State.WithState`), JSON body and URL query extraction, `Common.Validation` integration, and extensible route lifecycle guards (`RouteExt`).

## Module Layout

| Module | Purpose |
| --- | --- |
| `AppFrame.Runner.HTTPServer.Core` | `Request`, `Response`, `Handler`, `Route`, `Server`, `FromRequest`, `FromRequestBody`, `FromRequestQuery`, and `serve` |
| `AppFrame.Runner.HTTPServer.RouteExt` | `RouteExt S I` with explicit lifecycle stages, `Query`/`Body` parameter wrappers, `ToRouteExt`, and `RouteExt.text`/`json`/`fromFn` builders |
| `AppFrame.Runner.HTTPServer.Helpers` | `Request.header`, `Request.queryParams`, `Request.queryParam`, `Request.queryJson`, `Request.json`, `Response.text`, `Response.json`, and `Server` route helpers |
| `AppFrame.Runner.HTTPServer.Json` | `withJsonBody`, `withValidatedJsonBody`, error responses (`400 invalid_json`, `422 validation_failed`), and default `FromRequestBody` instance |
| `AppFrame.Runner.HTTPServer.Query` | `FromQuery`, `withQueryInput`, `withValidatedQueryInput`, `400 invalid_query`, and default `FromRequestQuery` instance |
| `AppFrame.Runner.HTTPServer.Attributes` | `@[http_route ...]`, `@[http_query_param ...]`, `@[http_body_param ...]`, and `registerRouteGuard` |

## Defining Routes with `@[http_route ...]`

Annotate plain Lean functions with `@[http_route (json|text)? <method> "/path"]`. The attribute generates:
- `<decl>.routeExt : ... → RouteExt S I`
- `<decl>.handler : ... → Handler S`
- `<decl>.route : ... → Route S`

```lean
structure CreateInput where
  id : String
  content : String
  deriving Lean.FromJson, Common.Validation.ValidateFields

structure SearchQuery where
  q : String
  tag : Option String := none
  deriving Lean.FromJson, Common.Validation.ValidateFields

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

### Codecs and Validation
- **`json` (default)**: Handlers return `α` or `IO α` with `[Lean.ToJson α]`. Parameters are extracted via `FromRequestBody`.
- **`text`**: Handlers return `String` or `IO String`. Parameters are extracted via `FromRequest` unless overridden with `@[http_query_param ...]` or `@[http_body_param ...]`.
- **Error responses**:
  - Invalid JSON body → `400` `{"error": "invalid_json", "message": "..."}`
  - Invalid query parameters → `400` `{"error": "invalid_query", "message": "..."}`
  - Failed `Common.Validation.Validatable` check → `422` `{"error": "validation_failed", "details": [...]}`

### Parameter Source Attributes
- **`@[http_query_param <param>]`**: Extracts `<param>` from URL query parameters using `FromRequestQuery`.
- **`@[http_body_param <param>]`**: Explicitly marks `<param>` to be extracted from the request body using `FromRequestBody` (JSON by default). Useful for symmetry when mixing query and body parameters, or for decoding a request body in a `text` route.

Both attributes can appear before or after `@[http_route ...]`.

## Building `RouteExt` Without Attributes

`HTTPServer.RouteExt` provides plain-Lean builders powered by the `ToRouteExt` typeclass (which `@[http_route ...]` also delegates to under the hood):

- `RouteExt.text method path f` — plain-text response (`String` or `IO String`), extracting parameters via `FromRequest`.
- `RouteExt.json method path f` — JSON response (`α` or `IO α` with `[Lean.ToJson α]`), extracting parameters via `FromRequestBody`.
- `HTTPServer.Query α` / `HTTPServer.Body α` — parameter wrapper types to extract from query parameters or request body without attributes (unwrapped automatically in `RouteExt S I`, so `I` contains `α` directly).

```lean
let searchRoute := HTTPServer.RouteExt.json "GET" "/search"
  (fun (q : HTTPServer.Query SearchQuery) => s!"Searching for {q.val.q}")

let createRoute := HTTPServer.RouteExt.json "POST" "/create-something" createSomething
  |>.withAfterValidation fun _ _ input => ...

let server := HTTPServer.Server.new
  |>.addRouteExt (HTTPServer.RouteExt.text "GET" "/hello-world" helloWorld)
  |>.addRouteExt createRoute
  |>.addRouteExt searchRoute
```

## Extraction Typeclasses (`HTTPServer.Core`)

`HTTPServer.Core` defines three scoped CPS extraction typeclasses, each with signature:

```lean
withExtracted : S → Request → (α → IO Response) → IO Response
```

1. **`FromRequest S α`**:
   - Built-in instances for `Request` (passes the raw incoming request) and any `[State.WithState S α]` (e.g., `SQLx.Pool`, `SQLx.TxNestable`, or app config fields).
   - Both `FromRequestBody` and `FromRequestQuery` have default (`priority := default`) instances delegating to `FromRequest`, so `Request` and `State.WithState` dependencies work in every route regardless of codec.
2. **`FromRequestBody S α`**:
   - Default (`priority := low`) instance in `HTTPServer.Json` decodes `req.body` with `Lean.FromJson α` and validates with `Common.Validation.Validatable α`.
3. **`FromRequestQuery S α`**:
   - Default (`priority := low`) instance in `HTTPServer.Query` decodes `req.queryParams` with `FromQuery α` and validates with `Common.Validation.Validatable α`.
   - `FromQuery α` itself has a `(priority := low)` instance from `Lean.FromJson α` that maps each `(k, v)` query pair to `(k, Lean.Json.str v)`.

### Custom Parsers
Models that only need standard JSON decoding just derive `Lean.FromJson` and `Common.Validation.ValidateFields`. To customize parsing—for example, decoding non-`String` fields (`Nat`, `Bool`) from query strings or parsing `?q=<json>`—implement `FromQuery` or `FromRequestQuery` (or `FromRequestBody`) directly on that type, which overrides the `(priority := low)` default.

## Low-Level `Request` Helpers

For handlers that take `req : HTTPServer.Request` directly:
- `req.header "user-agent"` — case-insensitive header lookup (`Option String`)
- `req.queryParams` — parsed `Array (String × String)` with `%XX` / `+` URL decoding
- `req.queryParam "q"` — first matching query parameter (`Option String`)
- `req.queryJson` — `Lean.Json` object built from `req.queryParams`
- `req.json` — parse `req.body` as `Except String α` via `Lean.FromJson`

## `RouteExt` Lifecycle

When you need custom middleware/guard stages around a typed route, use `RouteExt S I` (or `HTTPServer.registerRouteGuard` from a compile-time attribute):

1. `beforeValidation : Array (S → Request → IO (Option Response))` — short-circuits if any guard returns `some res`.
2. `validate : S → Request → (I → IO Response) → IO Response` — extracts and validates `I` in CPS so `State.WithState` resources stay scoped.
3. `afterValidation : Array (S → Request → I → IO (Option Response))` — runs with the validated `I`; short-circuits on `some res`.
4. `handle : S → Request → I → IO Response` — produces the final response.

## Server Setup

```lean
let server := HTTPServer.Server.new
  |>.addRoute helloWorld.route
  |>.addRoute createSomething.route
  |>.addRoute search.route
  |>.getPure "/pure" (fun req => HTTPServer.Response.text s!"Pure response for {req.path}")
server.serve "127.0.0.1:3000"
```

Use `HTTPServer.Server.withState appState` instead of `HTTPServer.Server.new` when routes inject dependencies from an application state struct.
