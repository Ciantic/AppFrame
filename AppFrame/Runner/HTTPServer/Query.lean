module

public import Lean.Data.Json
public import AppFrame.Common.Validation.Core
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Helpers
public import AppFrame.Runner.HTTPServer.Json

namespace AppFrame.Runner.HTTPServer

/-- Typeclass for decoding URL query parameters (`Array (String × String)`) into `α`. -/
public class FromQuery (α : Type) where
  fromQuery : Array (String × String) → Except String α

public instance (priority := low) {α : Type} [Lean.FromJson α] : FromQuery α where
  fromQuery params :=
    let fields := params.toList.map fun (k, v) => (k, Lean.Json.str v)
    fields |> Lean.Json.mkObj |> Lean.fromJson?

/-- Construct a `400 Bad Request` JSON error response for invalid query parameters. -/
public def Response.badRequestQuery (message : String) : Response :=
  JsonErrorResponse.mk "invalid_query" message |> Response.json (status := 400)

/-- Parse `req.queryParams` into `α`, short-circuiting with `400` on failure. -/
public def withQueryInput {α : Type} [FromQuery α] (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.queryParams : Except String α) with
  | .error err => Response.badRequestQuery err |> pure
  | .ok val => k val

/-- Parse `req.queryParams` into `α` and validate it with `Validatable`, short-circuiting with `400` or `422`. -/
public def withValidatedQueryInput {α : Type} [FromQuery α] [AppFrame.Common.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.queryParams : Except String α) with
  | .error err => Response.badRequestQuery err |> pure
  | .ok val =>
    match AppFrame.Common.Validation.validate val with
    | .errors errs => Response.validationError errs |> pure
    | .ok valid => k valid

public instance (priority := low) {S α : Type} [FromQuery α] [AppFrame.Common.Validation.Validatable α] :
    FromRequestQuery S α where
  withExtracted _ req k := withValidatedQueryInput req k

end AppFrame.Runner.HTTPServer
