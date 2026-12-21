module

public import Lean.Data.Json
public import AppFrame.State.Core
public import AppFrame.Schema.Core

namespace AppFrame.Api

/-- Transport-agnostic request or response body content. -/
public inductive BodyContent where
  | empty
  | text (value : String)
  | json (value : Lean.Json)
  deriving Inhabited

/-- Optional HTTP-specific request metadata attached when a request arrives via HTTP. -/
public structure HttpRequestMeta where
  method : String
  path : String
  rawQuery : String := ""
  headers : Array (String × String) := #[]
  deriving Repr, BEq, Inhabited

/-- Incoming transport-agnostic API request passed to a handler. -/
public structure Request where
  operationId : Option String := none
  metadata : Array (String × String) := #[]
  query : Array (String × String) := #[]
  body : BodyContent := .empty
  http? : Option HttpRequestMeta := none
  deriving Inhabited

/-- Optional HTTP-specific response metadata (status code and headers). -/
public structure HttpResponseMeta where
  status : UInt16 := 200
  headers : Array (String × String) := #[]
  deriving Repr, BEq, Inhabited

/-- Outgoing transport-agnostic API response returned by a handler. -/
public structure Response where
  ok : Bool := true
  errorCode? : Option String := none
  body : BodyContent := .empty
  http? : Option HttpResponseMeta := none
  deriving Inhabited

/-- A single error variant (wire `code` and optional HTTP `status` hint) exposed by a route. -/
public structure RouteErrorVariant where
  code : String
  status : UInt16 := 400
  deriving Repr, BEq, Inhabited

/-- Schema and status metadata for a typed error (or error group) that a route may return. -/
public structure RouteErrorSpec where
  schema : AppFrame.Schema.SchemaExpr
  variants : Array RouteErrorVariant := #[]
  deriving Repr, BEq, Inhabited

/-- Append `extra` error specs to `existing`, skipping exact duplicates. -/
public def appendUniqueErrors (existing extra : Array RouteErrorSpec) : Array RouteErrorSpec :=
  extra.foldl (fun acc spec =>
    if acc.contains spec then acc else acc.push spec) existing

/-- Typeclass for scoped extraction of a handler parameter `I` from state `S` and `Request`. -/
public class FromRequest (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response
  errors : Array RouteErrorSpec := #[]

public instance {S : Type} : FromRequest S Request where
  withExtracted _ req k := k req

public instance (priority := low) {S I : Type} [AppFrame.State.FromState S I] : FromRequest S I where
  withExtracted s _ k := AppFrame.State.FromState.fromState s |> k

/-- Typeclass for scoped extraction of a request body handler parameter `I`. -/
public class FromRequestBody (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response
  databaseKeys : List Lean.Name := []
  bodySchema? : Option AppFrame.Schema.SchemaExpr := none
  errors : Array RouteErrorSpec := #[]

public instance (priority := default) {S I : Type} [FromRequest S I] : FromRequestBody S I where
  withExtracted := FromRequest.withExtracted
  errors := FromRequest.errors S I

/-- Typeclass for scoped extraction of a query-parameter handler parameter `I`. -/
public class FromRequestQuery (S : Type) (I : Type) where
  withExtracted : S → Request → (I → IO Response) → IO Response
  querySchema? : Option AppFrame.Schema.SchemaExpr := none
  errors : Array RouteErrorSpec := #[]

public instance (priority := default) {S I : Type} [FromRequest S I] : FromRequestQuery S I where
  withExtracted := FromRequest.withExtracted
  errors := FromRequest.errors S I

/-- A request handler producing an `Api.Response` in `IO`. -/
public abbrev Handler (S : Type) := S → Request → IO Response

end AppFrame.Api
