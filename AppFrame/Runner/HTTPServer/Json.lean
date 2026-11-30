import Lean.Data.Json
import AppFrame.Common.Validation.Core
import AppFrame.Runner.HTTPServer.Core
import AppFrame.Runner.HTTPServer.Helpers

namespace HTTPServer

/-- Error payload returned when a JSON request body fails to parse or decode. -/
structure JsonErrorResponse where
  error : String
  message : String
  deriving Lean.ToJson

/-- Error payload returned when a decoded JSON request body fails validation. -/
structure ValidationErrorResponse where
  error : String
  details : Array Common.Validation.ValidationError
  deriving Lean.ToJson

/-- Construct a `400 Bad Request` JSON error response. -/
def Response.badRequestJson (message : String) : Response :=
  Response.json (JsonErrorResponse.mk "invalid_json" message) (status := 400)

/-- Construct a `422 Unprocessable Entity` JSON validation error response. -/
def Response.validationError (errs : Array Common.Validation.ValidationError) : Response :=
  Response.json (ValidationErrorResponse.mk "validation_failed" errs) (status := 422)

/-- Parse `req.body` as JSON into `α`, short-circuiting with `400` on failure. -/
def withJsonBody {α : Type} [Lean.FromJson α] (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => pure (Response.badRequestJson err)
  | .ok val => k val

/-- Parse `req.body` as JSON and validate it with `Validatable`, short-circuiting with `400` or `422` on failure. -/
def withValidatedJsonBody {α : Type} [Lean.FromJson α] [Common.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (req.json : Except String α) with
  | .error err => pure (Response.badRequestJson err)
  | .ok val =>
    match Common.Validation.validate val with
    | .errors errs => pure (Response.validationError errs)
    | .ok valid => k valid

/-- Typeclass for scoped extraction of a `@[http_route ...]` JSON handler parameter `α` (requiring `Validatable` for JSON bodies). -/
class FromJsonRequest (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

instance (priority := default) {S α : Type} [FromRequest S α] : FromJsonRequest S α where
  withExtracted := FromRequest.withExtracted

instance (priority := low) {S α : Type} [Lean.FromJson α] [Common.Validation.Validatable α] :
    FromJsonRequest S α where
  withExtracted _ req k := withValidatedJsonBody req k

/-- Typeclass for scoped extraction of a `@[http_route ... (validate := false)]` JSON handler parameter `α`. -/
class FromJsonRequestUnvalidated (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

instance (priority := default) {S α : Type} [FromRequest S α] : FromJsonRequestUnvalidated S α where
  withExtracted := FromRequest.withExtracted

instance (priority := low) {S α : Type} [Lean.FromJson α] : FromJsonRequestUnvalidated S α where
  withExtracted _ req k := withJsonBody req k

/-- Helper used by `@[http_route ...]` (JSON) to bind extracted parameters. -/
def bindExtractJson {S α : Type} [FromJsonRequest S α] (state : S) (req : Request)
    (k : α → IO Response) : IO Response :=
  FromJsonRequest.withExtracted state req k

/-- Helper used by `@[http_route ... (validate := false)]` (JSON) to bind extracted parameters. -/
def bindExtractJsonUnvalidated {S α : Type} [FromJsonRequestUnvalidated S α] (state : S)
    (req : Request) (k : α → IO Response) : IO Response :=
  FromJsonRequestUnvalidated.withExtracted state req k

end HTTPServer
