module

public import Lean.Data.Json
public import AppFrame.Common.Validation.Core
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Helpers

namespace HTTPServer

/-- Error payload returned when a JSON request body fails to parse or decode. -/
public structure JsonErrorResponse where
  error : String
  message : String
  deriving Lean.ToJson

/-- Error payload returned when a decoded JSON request body fails validation. -/
public structure ValidationErrorResponse where
  error : String
  details : Array Common.Validation.ValidationError
  deriving Lean.ToJson

/-- Construct a `400 Bad Request` JSON error response. -/
public def Response.badRequestJson (message : String) : Response :=
  Response.json (JsonErrorResponse.mk "invalid_json" message) (status := 400)

/-- Construct a `422 Unprocessable Entity` JSON validation error response. -/
public def Response.validationError (errs : Array Common.Validation.ValidationError) : Response :=
  Response.json (ValidationErrorResponse.mk "validation_failed" errs) (status := 422)

/-- Parse `req.body` as JSON into `α`, short-circuiting with `400` on failure. -/
public def withJsonBody {α : Type} [Lean.FromJson α] (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => pure (Response.badRequestJson err)
  | .ok val => k val

/-- Parse `req.body` as JSON and validate it with `Validatable`, short-circuiting with `400` or `422` on failure. -/
public def withValidatedJsonBody {α : Type} [Lean.FromJson α] [Common.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => pure (Response.badRequestJson err)
  | .ok val =>
    match Common.Validation.validate val with
    | .errors errs => pure (Response.validationError errs)
    | .ok valid => k valid

/-- Typeclass for scoped extraction of a `@[http_route ...]` JSON handler parameter `α` (requiring `Validatable` for JSON bodies). -/
public class FromJsonRequest (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromJsonRequest S α where
  withExtracted := FromRequest.withExtracted

public instance (priority := low) {S α : Type} [Lean.FromJson α] [Common.Validation.Validatable α] :
    FromJsonRequest S α where
  withExtracted _ req k := withValidatedJsonBody req k

/-- Typeclass for scoped extraction of a `@[http_route ... (validate := false)]` JSON handler parameter `α`. -/
public class FromJsonRequestUnvalidated (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromJsonRequestUnvalidated S α where
  withExtracted := FromRequest.withExtracted

public instance (priority := low) {S α : Type} [Lean.FromJson α] : FromJsonRequestUnvalidated S α where
  withExtracted _ req k := withJsonBody req k

end HTTPServer
