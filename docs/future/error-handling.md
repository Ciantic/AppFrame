# Future: Typed Application Error Handling

> [!NOTE]
> This note describes a possible extension. `AppError`, its attributes, and the
> derived HTTP response instances do not exist yet.

## Why Centralize Application Errors

Application handlers repeatedly need to turn an expected failure into both a typed
Lean result and an HTTP response:

```lean
inductive OrderError where
  | notFound (id : String)
  | alreadyExists (id : String)
  | unavailable (service : String)
```

Without shared machinery, each application writes the same `code`, `message`, and
status mapping, plus an `IntoResponse` instance for `IO (Except Error Result)`.
That repetition is particularly noticeable in HTTP-only examples, but expected
failures also need to remain usable from CLI, batch, or background-processing
boundaries.

The proposed design therefore separates:

1. A domain error represented by an inductive type.
2. A protocol describing how that error maps to an HTTP error.
3. Generic response conversion owned by `AppFrame.HTTP`.
4. A deriving macro for the common cases.

## Typed Handler Results

Expected failures should remain visible in handler types:

```lean
def findOrder (id : String) : IO (Except OrderError Order) := do
  if id == "missing" then
    return .error (.notFound id)
  return .ok ⟨id⟩
```

`Option` is suitable when callers need no reason for absence. `Except` is better
when an absent resource, conflict, unavailable dependency, and similar outcomes
must remain distinguishable. Thrown `IO` errors should continue to represent
unexpected infrastructure or programming failures.

## Base HTTP Error Protocol

The lowest-level reusable part can be a typeclass in the HTTP layer:

```lean
public class HttpError (ε : Type) where
  status : ε → UInt16
  code : ε → String
  message : ε → Option String
```

Messages are optional. Some clients should receive only a stable machine-readable
code, while other cases benefit from a static or value-dependent explanation.

A possible generic implementation would then convert every typed route result:

```lean
HTTP.IntoResponse
  HTTP.JsonMode
  (IO (Except ε α))
```

Success values become normal JSON responses. Error values produce an object
containing `error` and, when present, `message`. The framework implementation would
conceptually do:

```lean
match ← action with
| .ok value => HTTP.Response.json value
| .error err =>
  let payload :=
    match HttpError.message err with
    | some message =>
      Lean.Json.mkObj [
        ("error", Lean.toJson (HttpError.code err)),
        ("message", Lean.toJson message)
      ]
    | none =>
      Lean.Json.mkObj [
        ("error", Lean.toJson (HttpError.code err))
      ]
  HTTP.Response.json payload (status := HttpError.status err)
```

The actual payload should preferably use named structures or a shared abstraction
rather than manually constructing this object throughout application code.

## Constructor Attributes

Common mappings should not require a hand-written `HttpError` instance. A possible
constructor attribute syntax is:

```lean
inductive OrderError where
  @[appError (status := 404)]
  | notFound (id : String)

  @[appError
    (status := 409)
    (code := "order_already_exists")
    (message := "An order with this ID already exists")]
  | alreadyExists (id : String)

  @[appError (status := 503, code := "orders_unavailable")]
  | unavailable (service : String)

  deriving AppError
```

For each constructor:

- `status` defaults to `400`.
- `code` defaults to the snake-case form of the constructor name.
- `message` is absent by default.
- A static `message` attribute includes that text in the response.
- Constructor payloads are not serialized automatically.

Thus the minimal case is:

```lean
inductive OrderError where
  | invalidOrder (id : String)
  deriving AppError
```

which defaults to:

```json
{"error":"invalid_order"}
```

with HTTP status 400.

## Dynamic Messages

An attribute should not try to become a general formatting language. A derived
mapping is useful for stable status, code, and static message values, while
parameter-dependent messages remain ordinary Lean functions:

```lean
private instance : HttpError OrderError where
  status
    | .notFound .. => 404
    | .alreadyExists .. => 409
    | .unavailable .. => 503

  code
    | .notFound .. => "order_not_found"
    | .alreadyExists .. => "order_already_exists"
    | .unavailable .. => "orders_unavailable"

  message
    | .notFound id => some s!"Order '{id}' was not found"
    | .alreadyExists _ => some "An order with this ID already exists"
    | .unavailable _ => none
```

A later refinement could support per-constructor helper methods or message
attributes referencing a named function, but that should not block the basic
deriving design.

## Deriving and Override Rules

`deriving AppError` is intended as convenience over `HttpError`, not a separate
runtime model. It can generate the same instance an application could write
manually.

Reasonable initial rules are:

- It supports `inductive` types.
- It generates `HttpError` only; it does not derive `Lean.ToJson` for the domain
  error itself.
- Every constructor has a deterministic error code.
- Duplicate explicit codes are rejected.
- Unknown or invalid status values are rejected during elaboration.
- Omitting the `AppError` attribute means 400 with no message.
- A manually declared `HttpError` instance takes precedence over deriving it.
- Constructor payloads are available only to explicit instances or named message
  helpers, preventing accidental leakage of secrets or internal data.

The precise namespace and spelling should be finalized during implementation. One
coherent possibility is to keep the business-facing marker and constructor
attribute named `AppError`/`appError`, while the generated protocol and generic
HTTP conversion live in `AppFrame.HTTP`.

## Architectural Boundary

HTTP status and response payloads are presentation concerns. They should not
change the result of equality, validation, persistence, or another non-HTTP use
of the domain error. `AppFrame` can keep the inductive error type ordinary and
attach only a small mapping protocol at the boundary.

An alternative is a transport-neutral `AppError` protocol containing `code` and
`message`, with `HttpError` extending it with `status`. That separation is worth
preferring if the same application errors are reused by queues, CLIs, or APIs with
their own transport conventions.

## Suggested Implementation Order

1. Add a shared HTTP error payload type and `HttpError`.
2. Add the generic `IntoResponse` instance for `IO (Except ε α)`.
3. Add focused tests for success, default 400, custom status, absent message, and
   present message.
4. Add `@[appError]` attribute metadata registration.
5. Add `deriving AppError` for the strict common case.
6. Convert a runnable example to demonstrate derived and manual mappings.

This sequence makes the protocol useful before the macro exists and keeps macro
failures from defining the core API.
