module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Helpers
public import AppFrame.HTTP.Error
public import AppFrame.HTTP.ErrorDeriving

namespace AppFrame.HTTP

/-- Generic JSON error payload used by low-level transport helpers (e.g. batching). -/
public structure JsonErrorResponse where
  error : String
  message : String
  deriving Lean.ToJson

/-- Typed HTTP error returned when a JSON request body fails to parse or decode. -/
@[http_error invalidJson 400]
public inductive InvalidJsonError where
  | invalidJson (message : String)
  deriving Repr, BEq, HttpError

/-- Typed HTTP error returned when a decoded request body or query fails `Validatable`. -/
@[http_error validationFailed 422]
public inductive ValidationFailedError where
  | validationFailed (details : Array AppFrame.Validation.ValidationError)
  deriving Repr, BEq, HttpError

/-- Construct a `400 Bad Request` JSON error response. -/
public def Response.badRequestJson (message : String) : Response :=
  InvalidJsonError.invalidJson message |> HttpError.toResponse

/-- Construct a `422 Unprocessable Entity` JSON validation error response. -/
public def Response.validationError (errs : Array AppFrame.Validation.ValidationError) : Response :=
  ValidationFailedError.validationFailed errs |> HttpError.toResponse

/-- Parse `req.body` as JSON into `α`, short-circuiting with `400` on failure. -/
public def withJsonBody {α : Type} [Lean.FromJson α] (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => Response.badRequestJson err |> pure
  | .ok val => k val

/-- Parse `req.body` as JSON and validate it with `Validatable`, short-circuiting with `400` or `422` on failure. -/
public def withValidatedJsonBody {α : Type} [Lean.FromJson α] [AppFrame.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => Response.badRequestJson err |> pure
  | .ok val =>
    match AppFrame.Validation.validate val with
    | .errors errs => Response.validationError errs |> pure
    | .ok valid => k valid

public instance (priority := low) {S I : Type} [Lean.FromJson I] [AppFrame.Validation.Validatable I]
    [AppFrame.Schema.OptSchema I] :
    FromRequestBody S I where
  withExtracted _ req k := withValidatedJsonBody req k
  bodySchema? := AppFrame.Schema.OptSchema.schema? I
  errors := appendUniqueErrors (HttpError.errorSpecs InvalidJsonError) (HttpError.errorSpecs ValidationFailedError)

end AppFrame.HTTP
