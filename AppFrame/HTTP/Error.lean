module

public import Lean.Data.Json
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Route
public import AppFrame.HTTP.Helpers

namespace AppFrame.HTTP

/-- Typeclass mapping a typed application error `ε` to both an HTTP `Response`
and static `RouteErrorSpec` metadata (Zod schema + `(code, status)` variants)
for route accumulation and SDK generation. -/
public class HttpError (ε : Type) where
  toResponse : ε → Response
  errorSpecs : Array RouteErrorSpec

/-- Encode an optional error payload field, omitting the key when `none` (matching Zod `exactOptional`). -/
public def HttpError.optField {α : Type} [Lean.ToJson α] (key : String) :
    Option α → List (String × Lean.Json)
  | some v => [(key, Lean.toJson v)]
  | none => []

/-- Build a JSON error `Response` with `"error": code`, optional payload fields,
and an optional `"message"` field. -/
public def HttpError.jsonResponse
    (status : UInt16)
    (code : String)
    (fields : List (String × Lean.Json) := [])
    (message : Option String := none) : Response :=
  let base : List (String × Lean.Json) := ("error", Lean.Json.str code) :: fields
  let allFields := match message with
    | some msg => base ++ [("message", Lean.Json.str msg)]
    | none => base
  Lean.Json.mkObj allFields |> Response.json (status := status)

/-- Compose two `HttpError` types via `Sum` (`E1 ⊕ E2`), accumulating both error specs. -/
public instance {E1 E2 : Type} [HttpError E1] [HttpError E2] : HttpError (E1 ⊕ E2) where
  toResponse
    | .inl e => HttpError.toResponse e
    | .inr e => HttpError.toResponse e
  errorSpecs := appendUniqueErrors (HttpError.errorSpecs E1) (HttpError.errorSpecs E2)

public instance (priority := high) {ε α : Type}
    [HttpError ε] [Lean.ToJson α] [AppFrame.Zod.OptZodSchema α] :
    IntoResponse JsonMode (IO (Except ε α)) where
  intoResponse act := do
    match ← act with
    | .ok val => Response.json val |> pure
    | .error err => HttpError.toResponse err |> pure
  outputSchema? := AppFrame.Zod.OptZodSchema.schema? α
  errors := HttpError.errorSpecs ε

public instance (priority := high) {ε α : Type}
    [HttpError ε] [Lean.ToJson α] [AppFrame.Zod.OptZodSchema α] :
    IntoResponse JsonMode (Except ε α) where
  intoResponse
    | .ok val => Response.json val |> pure
    | .error err => HttpError.toResponse err |> pure
  outputSchema? := AppFrame.Zod.OptZodSchema.schema? α
  errors := HttpError.errorSpecs ε

public instance (priority := high) {ε : Type} [HttpError ε] :
    IntoResponse TextMode (IO (Except ε String)) where
  intoResponse act := do
    match ← act with
    | .ok val => Response.text val |> pure
    | .error err => HttpError.toResponse err |> pure
  outputSchema? := some .string
  errors := HttpError.errorSpecs ε

public instance (priority := high) {ε : Type} [HttpError ε] :
    IntoResponse TextMode (Except ε String) where
  intoResponse
    | .ok val => Response.text val |> pure
    | .error err => HttpError.toResponse err |> pure
  outputSchema? := some .string
  errors := HttpError.errorSpecs ε

/-- Record `ε`'s error specs on a `Route`'s `RouteMeta`. -/
public def Route.withErrors {SOut SIn : Type} (route : Route SOut SIn)
    (ε : Type) [HttpError ε] : Route SOut SIn :=
  route.withErrorSpecs (HttpError.errorSpecs ε)

/-- Return a copy of `mw` that also records `ε`'s error specs on `RouteMeta`. -/
public def Middleware.withErrors {SOut SIn : Type} (mw : Middleware SOut SIn)
    (ε : Type) [HttpError ε] : Middleware SOut SIn :=
  mw.withMeta fun m => m.addErrors (HttpError.errorSpecs ε)

/-- Lift a short-circuiting typed guard `S → Request → IO (Option ε)` into a `Middleware S S`
that converts `some err` via `HttpError.toResponse` and records `ε` on `RouteMeta`. -/
public def Middleware.guardAppError {S ε : Type} [HttpError ε]
    (g : S → Request → IO (Option ε)) : Middleware S S :=
  Middleware.ofFn (fun next state req => do
    if let some err ← g state req then
      return HttpError.toResponse err
    next state req)
    |>.withErrors ε

/-- Lift a fallible `S → Request → IO (Except ε α)` extractor into a state-enriching
`Middleware S (WithCtx α S)` that converts `.error err` via `HttpError.toResponse`
and records `ε` on `RouteMeta`. -/
public def Middleware.provideAppError {S ε α : Type} [HttpError ε]
    (f : S → Request → IO (Except ε α)) :
    Middleware S (AppFrame.State.WithCtx α S) :=
  Middleware.ofFn (fun next state req => do
    match ← f state req with
    | .ok ctx => next { ctx, inner := state } req
    | .error err => return HttpError.toResponse err)
    |>.withErrors ε

end AppFrame.HTTP
