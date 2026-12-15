# Future: WebSocket Transport

> [!NOTE]
> This note outlines unimplemented design ideas for adding a WebSocket transport on top of [AppFrame/Api.lean](../../AppFrame/Api.lean), mirroring the thin adapter pattern in [AppFrame/HTTP/Adapter.lean](../../AppFrame/HTTP/Adapter.lean).

## Mental Model

Because `Api.Route`, `Api.Router`, `Api.Request`, and `Api.Response` are transport-agnostic and every route carries a required `operationId : String`, a WebSocket adapter (`AppFrame/WebSocket/`) can dispatch messages directly to an existing `Api.Router S` without duplicating validation, error schemas, or authorization logic.

In Rust FFI (for example via `tokio-tungstenite` or a `hyper` upgrade handler), each accepted socket would hold a connection-scoped state `S` and dispatch incoming frames to `route.toHandler state apiReq`.

## Wire Envelope & `Api.Request` / `Api.Response` Mapping

A lightweight JSON RPC envelope maps directly onto `Api.Request` and `Api.Response` without HTTP status codes or JSON serialize/re-parse round-trips:

```json
// Client → Server
{ "id": "req-1", "operationId": "queryInvoice", "query": { "q": "{\"limit\":10}" } }

// Server → Client
{ "id": "req-1", "ok": true, "body": [ ... ] }
```

- `operationId` selects the `Api.Route` from `router.routes`.
- `query` populates `Api.Request.query`, `body` populates `Api.Request.body` as `.json` (or `.empty`), and `http?` remains `none`.
- `Api.Response.ok`, `errorCode?`, and `body` (`.json` / `.text` / `.empty`) serialize straight into the response frame.
- `AppFrame.Batching` can be exposed over the same socket by routing `"batch"` messages to `BatchExecutor.execute`.

## Connection-Time Authentication

Unlike HTTP, WebSockets are connection-oriented. Instead of running `UserService.Permissions.authenticate` on every message, the adapter can authenticate once during the HTTP upgrade handshake (using the upgrade headers/token) and inject `Principal` into the connection's state via `AppFrame.State.WithCtx Principal S`.

Because `requirePerm`, `requirePerms`, `afterTenantPerm`, and repository `*Authorizer` instances read `Principal` from state via `FromState S Principal`, they work unchanged on routes mounted on a connection-authenticated `Api.Router (WithCtx Principal S)`.

## Caveats & Open Questions

- **HTTP-only routes**: Handlers that explicitly request `HTTP.Request` will fail cleanly with `httpContextRequired` when invoked over WebSockets.
- **SDK generation**: `AppFrame.SDK.ApiSpec` already collects `operationId`, `querySchema`, `bodySchema`, `outputSchema`, and `errors` regardless of `http?`, so a future TypeScript WebSocket client emitter can reuse the same `ApiSpec`.
- **Server push / subscriptions**: `Api.Route` models request/response; streaming updates or pub-sub events would likely be a separate `Subscription` / `Sink` abstraction rather than squeezing them into `Handler S`.
