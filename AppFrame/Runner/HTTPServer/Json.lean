module

public import Lean.Data.Json
public import AppFrame.Common.Validation.Core
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Helpers

namespace AppFrame.Runner.HTTPServer

/-- Error payload returned when a JSON request body fails to parse or decode. -/
public structure JsonErrorResponse where
  error : String
  message : String
  deriving Lean.ToJson

/-- Error payload returned when a decoded JSON request body fails validation. -/
public structure ValidationErrorResponse where
  error : String
  details : Array AppFrame.Common.Validation.ValidationError
  deriving Lean.ToJson

/-- Construct a `400 Bad Request` JSON error response. -/
public def Response.badRequestJson (message : String) : Response :=
  JsonErrorResponse.mk "invalid_json" message |> Response.json (status := 400)

/-- Construct a `422 Unprocessable Entity` JSON validation error response. -/
public def Response.validationError (errs : Array AppFrame.Common.Validation.ValidationError) : Response :=
  ValidationErrorResponse.mk "validation_failed" errs |> Response.json (status := 422)

/-- Parse `req.body` as JSON into `α`, short-circuiting with `400` on failure. -/
public def withJsonBody {α : Type} [Lean.FromJson α] (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => Response.badRequestJson err |> pure
  | .ok val => k val

/-- Parse `req.body` as JSON and validate it with `Validatable`, short-circuiting with `400` or `422` on failure. -/
public def withValidatedJsonBody {α : Type} [Lean.FromJson α] [AppFrame.Common.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => Response.badRequestJson err |> pure
  | .ok val =>
    match AppFrame.Common.Validation.validate val with
    | .errors errs => Response.validationError errs |> pure
    | .ok valid => k valid

public instance (priority := low) {S α : Type} [Lean.FromJson α] [AppFrame.Common.Validation.Validatable α] :
    FromRequestBody S α where
  withExtracted _ req k := withValidatedJsonBody req k

end AppFrame.Runner.HTTPServer
