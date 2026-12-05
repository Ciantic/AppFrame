module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Helpers
public import AppFrame.HTTP.Error
public import AppFrame.HTTP.ErrorDeriving
public import AppFrame.HTTP.Json

namespace AppFrame.HTTP

/-- Typeclass for decoding URL query parameters (`Array (String × String)`) into `α`. -/
public class FromQuery (α : Type) where
  fromQuery : Array (String × String) → Except String α

public instance (priority := low) {α : Type} [Lean.FromJson α] : FromQuery α where
  fromQuery params :=
    let fields := params.toList.map fun (k, v) => (k, Lean.Json.str v)
    fields |> Lean.Json.mkObj |> Lean.fromJson?

/-- Typed HTTP error returned when URL query parameters fail to decode. -/
@[http_error invalidQuery 400]
public inductive InvalidQueryError where
  | invalidQuery (message : String)
  deriving Repr, BEq, HttpError

/-- Construct a `400 Bad Request` JSON error response for invalid query parameters. -/
public def Response.badRequestQuery (message : String) : Response :=
  InvalidQueryError.invalidQuery message |> HttpError.toResponse

/-- Parse `req.queryParams` into `α`, short-circuiting with `400` on failure. -/
public def withQueryInput {α : Type} [FromQuery α] (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.queryParams : Except String α) with
  | .error err => Response.badRequestQuery err |> pure
  | .ok val => k val

/-- Parse `req.queryParams` into `α` and validate it with `Validatable`, short-circuiting with `400` or `422`. -/
public def withValidatedQueryInput {α : Type} [FromQuery α] [AppFrame.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.queryParams : Except String α) with
  | .error err => Response.badRequestQuery err |> pure
  | .ok val =>
    match AppFrame.Validation.validate val with
    | .errors errs => Response.validationError errs |> pure
    | .ok valid => k valid

public instance (priority := low) {S I : Type} [FromQuery I] [AppFrame.Validation.Validatable I]
    [AppFrame.Zod.OptZodSchema I] :
    FromRequestQuery S I where
  withExtracted _ req k := withValidatedQueryInput req k
  querySchema? := AppFrame.Zod.OptZodSchema.schema? I
  errors := appendUniqueErrors (HttpError.errorSpecs InvalidQueryError) (HttpError.errorSpecs ValidationFailedError)

end AppFrame.HTTP
