# Future: MQTT Transport

> [!NOTE]
> This note outlines unimplemented design ideas for adding an MQTT transport on top of [AppFrame/Api.lean](../../AppFrame/Api.lean), suitable for IoT or brokered pub-sub workloads.

## Mental Model

An `AppFrame/MQTT/` adapter (for example backed by `rumqttc` in `ffi/`) would subscribe to configured topics on an MQTT broker and dispatch incoming `PUBLISH` messages to an `Api.Router S` by `operationId`—reusing the same validation, `ApiError` handling, and `SQLx` state injection as HTTP and Batching.

## Topic-to-Route Dispatch & Payloads

Two straightforward ways to map topics to `Api.Route`:

1. **Convention-based**: subscribe to `<prefix>/+` (e.g. `app/cmd/<operationId>`) and look up the route directly by `route.operationId`.
2. **Explicit binding**: add an optional `mqtt? : Option MqttBinding := none` field on `Api.Route` (paralleling `http? : Option HttpBinding`), specifying a topic pattern and QoS.

Incoming payloads decode into `Api.BodyContent` (`.json` when valid JSON or `.text` otherwise; if binary sensor/protobuf payloads are needed later, `Api.BodyContent` can gain a `.bytes (value : ByteArray)` constructor). MQTT v5 user properties can be forwarded into `Api.Request.metadata`.

## Request/Response vs. Fire-and-Forget

- **Request/Response (MQTT v5)**: if the incoming packet carries `Response Topic` and `Correlation Data`, the adapter publishes `Api.Response` (`.json` / `errorCode?` / `ok`) back to the reply topic.
- **Fire-and-forget**: for telemetry or command topics without a `Response Topic`, the adapter runs `route.toHandler` and logs failures (`!res.ok`) without publishing a reply.

## Authentication & Caveats

- **Authentication**: MQTT connections authenticate at the broker/connect boundary (username/password, client cert, or JWT). The adapter can map the authenticated client identity into `State.WithCtx Principal S` once per connection (or per-tenant device principal), letting `requirePerm` and repository `*Authorizer`s run unchanged.
- **Idempotency & QoS**: MQTT QoS 1/2 redeliveries mean handlers invoked over MQTT should be idempotent (or use `DbMergeable` / idempotency keys).
- **HTTP-only routes**: Routes that extract `HTTP.Request` are incompatible with MQTT and will return `httpContextRequired`.
