module

public import Lean.Data.Json
public import AppFrame.Common.Validation.Core
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Helpers
public import AppFrame.Runner.HTTPServer.Json

namespace HTTPServer

/-- Typeclass for decoding URL query parameters (`Array (String × String)`) into `α`. -/
public class FromQuery (α : Type) where
  fromQuery : Array (String × String) → Except String α

public instance (priority := low) {α : Type} [Lean.FromJson α] : FromQuery α where
  fromQuery params :=
    let fields := params.toList.map fun (k, v) => (k, Lean.Json.str v)
    Lean.fromJson? (Lean.Json.mkObj fields)

/-- Construct a `400 Bad Request` JSON error response for invalid query parameters. -/
public def Response.badRequestQuery (message : String) : Response :=
  Response.json (JsonErrorResponse.mk "invalid_query" message) (status := 400)

/-- Parse `req.queryParams` into `α`, short-circuiting with `400` on failure. -/
public def withQueryInput {α : Type} [FromQuery α] (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.queryParams : Except String α) with
  | .error err => pure (Response.badRequestQuery err)
  | .ok val => k val

/-- Parse `req.queryParams` into `α` and validate it with `Validatable`, short-circuiting with `400` or `422`. -/
public def withValidatedQueryInput {α : Type} [FromQuery α] [Common.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.queryParams : Except String α) with
  | .error err => pure (Response.badRequestQuery err)
  | .ok val =>
    match Common.Validation.validate val with
    | .errors errs => pure (Response.validationError errs)
    | .ok valid => k valid

/-- Typeclass for scoped extraction of a `@[http_query_param]` handler parameter `α` (validated). -/
public class FromQueryRequest (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromQueryRequest S α where
  withExtracted := FromRequest.withExtracted

public instance (priority := low) {S α : Type} [FromQuery α] [Common.Validation.Validatable α] :
    FromQueryRequest S α where
  withExtracted _ req k := withValidatedQueryInput req k

/-- Typeclass for scoped extraction of a `@[http_query_param]` handler parameter `α` when `(validate := false)`. -/
public class FromQueryRequestUnvalidated (S : Type) (α : Type) where
  withExtracted : S → Request → (α → IO Response) → IO Response

public instance (priority := default) {S α : Type} [FromRequest S α] : FromQueryRequestUnvalidated S α where
  withExtracted := FromRequest.withExtracted

public instance (priority := low) {S α : Type} [FromQuery α] : FromQueryRequestUnvalidated S α where
  withExtracted _ req k := withQueryInput req k

end HTTPServer
