module

public import Lean.Data.Json
public import AppFrame.Api.Core
public import AppFrame.Api.Route
public import AppFrame.Api.Helpers

namespace AppFrame.Api

/-- Typeclass mapping a typed application error `ε` to both an `Api.Response`
and static `RouteErrorSpec` metadata (schema + `(code, status)` variants)
for route accumulation and SDK generation. -/
public class ApiError (ε : Type) where
  toResponse : ε → Response
  errorSpecs : Array RouteErrorSpec

/-- Encode an optional error payload field, omitting the key when `none` (matching Zod `exactOptional`). -/
public def ApiError.optField {α : Type} [Lean.ToJson α] (key : String) :
    Option α → List (String × Lean.Json)
  | some v => [(key, Lean.toJson v)]
  | none => []

/-- Build a JSON error `Response` with `"error": code`, optional payload fields,
and an optional `"message"` field. -/
public def ApiError.jsonResponse
    (status : UInt16 := 400)
    (code : String)
    (fields : List (String × Lean.Json) := [])
    (message : Option String := none) : Response :=
  let base : List (String × Lean.Json) := ("error", Lean.Json.str code) :: fields
  let allFields := match message with
    | some msg => base ++ [("message", Lean.Json.str msg)]
    | none => base
  { ok := false
    errorCode? := some code
    body := .json (Lean.Json.mkObj allFields)
    http? := some { status } }

/-- Compose two `ApiError` types via `Sum` (`E1 ⊕ E2`), accumulating both error specs. -/
public instance {E1 E2 : Type} [ApiError E1] [ApiError E2] : ApiError (E1 ⊕ E2) where
  toResponse
    | .inl e => ApiError.toResponse e
    | .inr e => ApiError.toResponse e
  errorSpecs := appendUniqueErrors (ApiError.errorSpecs E1) (ApiError.errorSpecs E2)

public instance (priority := high) {ε α : Type}
    [ApiError ε] [Lean.ToJson α] [AppFrame.Schema.OptSchema α] :
    IntoResponse JsonMode (IO (Except ε α)) where
  intoResponse act := do
    match ← act with
    | .ok val => Response.json val |> pure
    | .error err => ApiError.toResponse err |> pure
  outputSchema? := AppFrame.Schema.OptSchema.schema? α
  errors := ApiError.errorSpecs ε

public instance (priority := high) {ε α : Type}
    [ApiError ε] [Lean.ToJson α] [AppFrame.Schema.OptSchema α] :
    IntoResponse JsonMode (Except ε α) where
  intoResponse
    | .ok val => Response.json val |> pure
    | .error err => ApiError.toResponse err |> pure
  outputSchema? := AppFrame.Schema.OptSchema.schema? α
  errors := ApiError.errorSpecs ε

public instance (priority := high) {ε : Type} [ApiError ε] :
    IntoResponse TextMode (IO (Except ε String)) where
  intoResponse act := do
    match ← act with
    | .ok val => Response.text val |> pure
    | .error err => ApiError.toResponse err |> pure
  outputSchema? := some .string
  errors := ApiError.errorSpecs ε

public instance (priority := high) {ε : Type} [ApiError ε] :
    IntoResponse TextMode (Except ε String) where
  intoResponse
    | .ok val => Response.text val |> pure
    | .error err => ApiError.toResponse err |> pure
  outputSchema? := some .string
  errors := ApiError.errorSpecs ε

/-- Record `ε`'s error specs on a `Route`'s `RouteMeta`. -/
public def Route.withErrors {SOut SIn : Type} (route : Route SOut SIn)
    (ε : Type) [ApiError ε] : Route SOut SIn :=
  route.withErrorSpecs (ApiError.errorSpecs ε)

/-- Return a copy of `mw` that also records `ε`'s error specs on `RouteMeta`. -/
public def Middleware.withErrors {SOut SIn : Type} (mw : Middleware SOut SIn)
    (ε : Type) [ApiError ε] : Middleware SOut SIn :=
  mw.withMeta fun m => m.addErrors (ApiError.errorSpecs ε)

/-- Lift a short-circuiting typed guard `S → Request → IO (Option ε)` into a `Middleware S S`
that converts `some err` via `ApiError.toResponse` and records `ε` on `RouteMeta`. -/
public def Middleware.guardAppError {S ε : Type} [ApiError ε]
    (g : S → Request → IO (Option ε)) : Middleware S S :=
  Middleware.ofFn (fun next state req => do
    if let some err ← g state req then
      return ApiError.toResponse err
    next state req)
    |>.withErrors ε

/-- Lift a fallible `S → Request → IO (Except ε α)` extractor into a state-enriching
`Middleware S (WithCtx α S)` that converts `.error err` via `ApiError.toResponse`
and records `ε` on `RouteMeta`. -/
public def Middleware.provideAppError {S ε α : Type} [ApiError ε]
    (f : S → Request → IO (Except ε α)) :
    Middleware S (AppFrame.State.WithCtx α S) :=
  Middleware.ofFn (fun next state req => do
    match ← f state req with
    | .ok ctx => next { ctx, inner := state } req
    | .error err => return ApiError.toResponse err)
    |>.withErrors ε

end AppFrame.Api
