module

public import AppFrame.Runner.HTTPServer.Core

namespace AppFrame.Runner.HTTPServer

/-- An extended typed HTTP route with explicit lifecycle stages:
1. `beforeValidation`: guards running before request parsing/validation (return `some res` to short-circuit).
2. `validate`: extracts and validates the request input `I` (scoped CPS so `WithState` resources stay live).
3. `afterValidation`: guards running after `validate` succeeds with the validated input `I`.
4. `handle`: executes the handler with the validated input `I`. -/
public structure RouteExt (S : Type) (I : Type) where
  method : String
  path : String
  beforeValidation : Array (S → Request → IO (Option Response)) := #[]
  validate : S → Request → (I → IO Response) → IO Response
  afterValidation : Array (S → Request → I → IO (Option Response)) := #[]
  handle : S → Request → I → IO Response
  operationId : Option String := none
  batchable : Bool := true
  transactional : Bool := false

/-- Build a CPS `RouteExt.validate` function from an `IO (Except Response I)` validator. -/
public def RouteExt.validateExcept {S I : Type} (f : S → Request → IO (Except Response I)) :
    S → Request → (I → IO Response) → IO Response :=
  fun state req k => do
    match ← f state req with
    | .ok input => k input
    | .error res => pure res

/-- Append a `beforeValidation` guard to a `RouteExt`. -/
public def RouteExt.withBeforeValidation {S I : Type} (route : RouteExt S I)
    (guard : S → Request → IO (Option Response)) : RouteExt S I :=
  { route with beforeValidation := route.beforeValidation.push guard }

/-- Append an `afterValidation` guard to a `RouteExt`. -/
public def RouteExt.withAfterValidation {S I : Type} (route : RouteExt S I)
    (guard : S → Request → I → IO (Option Response)) : RouteExt S I :=
  { route with afterValidation := route.afterValidation.push guard }

/-- Set the `operationId` on a `RouteExt`. -/
public def RouteExt.withOperationId {S I : Type} (route : RouteExt S I) (operationId : String) : RouteExt S I :=
  { route with operationId := some operationId }

/-- Set whether a `RouteExt` can be invoked inside a batch request. -/
public def RouteExt.withBatchable {S I : Type} (route : RouteExt S I) (batchable : Bool) : RouteExt S I :=
  { route with batchable }

/-- Set whether a `RouteExt` can be invoked inside a batch transaction block. -/
public def RouteExt.withTransactional {S I : Type} (route : RouteExt S I) (transactional : Bool) : RouteExt S I :=
  { route with transactional }

/-- Compile a `RouteExt S I` into an erased `Handler S` executing all stages in order. -/
public def RouteExt.toHandler {S I : Type} (route : RouteExt S I) : Handler S :=
  fun state req => do
    for guard in route.beforeValidation do
      if let some res ← guard state req then
        return res
    route.validate state req fun input => do
      for guard in route.afterValidation do
        if let some res ← guard state req input then
          return res
      route.handle state req input

/-- Erase a `RouteExt S I` into a `Route S` for server registration. -/
public def RouteExt.toRoute {S I : Type} (route : RouteExt S I) : Route S :=
  { method := route.method
    path := route.path
    handler := route.toHandler
    operationId := route.operationId
    batchable := route.batchable
    transactional := route.transactional }

/-- Marker wrapper for extracting a handler parameter from URL query parameters. -/
public structure Query (α : Type) where
  val : α
  deriving Repr, BEq

/-- Marker wrapper for explicitly extracting a handler parameter from the request body. -/
public structure Body (α : Type) where
  val : α
  deriving Repr, BEq

/-- Route mode for plain-text responses (`FromRequest` default parameter extraction). -/
public structure TextMode

/-- Route mode for JSON responses (`FromRequestBody` default parameter extraction). -/
public structure JsonMode

/-- Typeclass converting a handler return value `R` into `IO Response` for a given route `Mode`. -/
public class IntoResponse (Mode : Type) (R : Type) where
  intoResponse : R → IO Response

/-- Typeclass extracting a single handler parameter of type `P` under `Mode`, exposing the
unwrapped value type `V` in `RouteExt S I` and reconstructing `P` via `toParam`. -/
public class ExtractParam (Mode : Type) (S : Type) (P : Type) (V : outParam Type) where
  withExtracted : S → Request → (V → IO Response) → IO Response
  toParam : V → P

public instance {S α : Type} [FromRequestQuery S α] :
    ExtractParam TextMode S (Query α) α where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk

public instance {S α : Type} [FromRequestQuery S α] :
    ExtractParam JsonMode S (Query α) α where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk

public instance {S α : Type} [FromRequestBody S α] :
    ExtractParam TextMode S (Body α) α where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk

public instance {S α : Type} [FromRequestBody S α] :
    ExtractParam JsonMode S (Body α) α where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk

public instance (priority := low) {S α : Type} [FromRequest S α] :
    ExtractParam TextMode S α α where
  withExtracted := FromRequest.withExtracted
  toParam := id

public instance (priority := low) {S α : Type} [FromRequestBody S α] :
    ExtractParam JsonMode S α α where
  withExtracted := FromRequestBody.withExtracted
  toParam := id

/-- Recursive typeclass turning a plain Lean function `F` (with 0 or more non-dependent
parameters) into the `validate` and `handle` stages of a `RouteExt S I`. -/
public class ToRouteExt (Mode : Type) (S : Type) (F : Type) (I : outParam Type) where
  validate : S → Request → (I → IO Response) → IO Response
  handle : F → S → Request → I → IO Response

public instance (priority := high) {Mode S A B Rest V I : Type}
    [ExtractParam Mode S A V] [ToRouteExt Mode S (B → Rest) I] :
    ToRouteExt Mode S (A → B → Rest) (V × I) where
  validate state req k :=
    ExtractParam.withExtracted (Mode := Mode) (P := A) state req fun v =>
      ToRouteExt.validate (Mode := Mode) (F := B → Rest) state req fun rest =>
        k (v, rest)
  handle f state req := fun (v, rest) =>
    ToRouteExt.handle (Mode := Mode) (f (ExtractParam.toParam (Mode := Mode) (S := S) v)) state req rest

public instance {Mode S A R V : Type}
    [ExtractParam Mode S A V] [IntoResponse Mode R] :
    ToRouteExt Mode S (A → R) V where
  validate state req k :=
    ExtractParam.withExtracted (Mode := Mode) (P := A) state req k
  handle f _ _ v :=
    IntoResponse.intoResponse (Mode := Mode) (f (ExtractParam.toParam (Mode := Mode) (S := S) v))

public instance (priority := low) {Mode S R : Type}
    [IntoResponse Mode R] :
    ToRouteExt Mode S R Unit where
  validate _ _ k := k ()
  handle r _ _ _ := IntoResponse.intoResponse (Mode := Mode) r

/-- Build a `RouteExt S I` from a plain Lean function `f : F` under `Mode`. -/
public def RouteExt.fromFn (Mode : Type) {S F I : Type} [ToRouteExt Mode S F I]
    (method path : String) (f : F) : RouteExt S I :=
  { method
    path
    validate := ToRouteExt.validate (Mode := Mode) (F := F)
    handle := ToRouteExt.handle (Mode := Mode) f }

/-- Build a plain-text `RouteExt S I` from a function returning `String` or `IO String`. -/
public def RouteExt.text {S F I : Type} [ToRouteExt TextMode S F I]
    (method path : String) (f : F) : RouteExt S I :=
  RouteExt.fromFn TextMode method path f

/-- Build a JSON `RouteExt S I` from a function returning `α` or `IO α`. -/
public def RouteExt.json {S F I : Type} [ToRouteExt JsonMode S F I]
    (method path : String) (f : F) : RouteExt S I :=
  RouteExt.fromFn JsonMode method path f

end AppFrame.Runner.HTTPServer
