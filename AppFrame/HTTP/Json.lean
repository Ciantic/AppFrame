module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Helpers

namespace AppFrame.HTTP

/-- Error payload returned when a JSON request body fails to parse or decode. -/
public structure JsonErrorResponse where
  error : String
  message : String
  deriving Lean.ToJson

/-- Error payload returned when a decoded JSON request body fails validation. -/
public structure ValidationErrorResponse where
  error : String
  details : Array AppFrame.Validation.ValidationError
  deriving Lean.ToJson

/-- Construct a `400 Bad Request` JSON error response. -/
public def Response.badRequestJson (message : String) : Response :=
  JsonErrorResponse.mk "invalid_json" message |> Response.json (status := 400)

/-- Construct a `422 Unprocessable Entity` JSON validation error response. -/
public def Response.validationError (errs : Array AppFrame.Validation.ValidationError) : Response :=
  ValidationErrorResponse.mk "validation_failed" errs |> Response.json (status := 422)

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
    [AppFrame.Zod.OptZodSchema I] :
    FromRequestBody S I where
  withExtracted _ req k := withValidatedJsonBody req k
  bodySchema? := AppFrame.Zod.OptZodSchema.schema? I

end AppFrame.HTTP
