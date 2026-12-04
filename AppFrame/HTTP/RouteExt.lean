module

public import AppFrame.HTTP.Core

namespace AppFrame.HTTP

/-- Wrapper around a validated route input `I` stored in `State.WithCtx (Validated I) S`
so `I` never shadows same-typed fields in `S` via `FromState`. -/
public structure Validated (I : Type) where
  val : I
  deriving Repr, BEq

/-- An extended HTTP route with an open splice point between its outer `middleware`
(which adapts `SOut` into `SIn`, e.g. via validation) and its inner `handle`. -/
public structure RouteExt (SOut : Type) (SIn : Type) where
  method : String
  path : String
  middleware : Middleware SOut SIn
  handle : Handler SIn
  operationId : Option String := none
  batchable : Bool := true
  transactional : Bool := false

/-- Lift a scoped CPS extractor `S → Request → (I → IO Response) → IO Response` into a
state-enriching validation `Middleware S (WithCtx (Validated I) S)`. -/
public def RouteExt.validateCps {S I : Type} (f : S → Request → (I → IO Response) → IO Response) :
    Middleware S (AppFrame.State.WithCtx (Validated I) S) :=
  fun next state req =>
    f state req fun input =>
      next { ctx := { val := input }, inner := state } req

/-- Build a state-enriching validation `Middleware` from an `IO (Except Response I)` validator. -/
public def RouteExt.validateExcept {S I : Type} (f : S → Request → IO (Except Response I)) :
    Middleware S (AppFrame.State.WithCtx (Validated I) S) :=
  fun next state req => do
    match ← f state req with
    | .ok input => next { ctx := { val := input }, inner := state } req
    | .error res => pure res

/-- Wrap a `RouteExt` with an outer `Middleware SNew SOut` running before `route.middleware`. -/
public def RouteExt.withMiddleware {SNew SOut SIn : Type} (route : RouteExt SOut SIn)
    (mw : Middleware SNew SOut) : RouteExt SNew SIn :=
  { route with middleware := mw.andThen route.middleware }

/-- Wrap `route.handle` with an inner `Middleware SIn SIn` (running after `route.middleware`, e.g. after validation). -/
public def RouteExt.withAfterValidation {SOut SIn : Type} (route : RouteExt SOut SIn)
    (mw : Middleware SIn SIn) : RouteExt SOut SIn :=
  { route with handle := mw route.handle }

/-- Convenience helper to wrap `route.handle` with a short-circuiting post-validation guard. -/
public def RouteExt.withAfterValidationGuard {SOut SIn I : Type}
    (route : RouteExt SOut (AppFrame.State.WithCtx (Validated I) SIn))
    (guard : SIn → Request → I → IO (Option Response)) :
    RouteExt SOut (AppFrame.State.WithCtx (Validated I) SIn) :=
  route.withAfterValidation fun next w req => do
    if let some res ← guard w.inner req w.ctx.val then
      return res
    next w req

/-- Set the `operationId` on a `RouteExt`. -/
public def RouteExt.withOperationId {SOut SIn : Type} (route : RouteExt SOut SIn) (operationId : String) : RouteExt SOut SIn :=
  { route with operationId := some operationId }

/-- Set whether a `RouteExt` can be invoked inside a batch request. -/
public def RouteExt.withBatchable {SOut SIn : Type} (route : RouteExt SOut SIn) (batchable : Bool) : RouteExt SOut SIn :=
  { route with batchable }

/-- Set whether a `RouteExt` can be invoked inside a batch transaction block. -/
public def RouteExt.withTransactional {SOut SIn : Type} (route : RouteExt SOut SIn) (transactional : Bool) : RouteExt SOut SIn :=
  { route with transactional }

/-- Compile a `RouteExt SOut SIn` into an erased `Handler SOut`. -/
public def RouteExt.toHandler {SOut SIn : Type} (route : RouteExt SOut SIn) : Handler SOut :=
  route.middleware route.handle

/-- Erase a `RouteExt SOut SIn` into a `Route SOut` for server registration. -/
public def RouteExt.toRoute {SOut SIn : Type} (route : RouteExt SOut SIn) : Route SOut :=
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

public instance {S I : Type} [FromRequestQuery S I] :
    ExtractParam TextMode S (Query I) I where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk

public instance {S I : Type} [FromRequestQuery S I] :
    ExtractParam JsonMode S (Query I) I where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk

public instance {S I : Type} [FromRequestBody S I] :
    ExtractParam TextMode S (Body I) I where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk

public instance {S I : Type} [FromRequestBody S I] :
    ExtractParam JsonMode S (Body I) I where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk

public instance (priority := low) {S I : Type} [FromRequest S I] :
    ExtractParam TextMode S I I where
  withExtracted := FromRequest.withExtracted
  toParam := id

public instance (priority := low) {S I : Type} [FromRequestBody S I] :
    ExtractParam JsonMode S I I where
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

/-- Build a `RouteExt S (WithCtx (Validated I) S)` from a plain Lean function `f : F` under `Mode`. -/
public def RouteExt.fromFn (Mode : Type) {S F I : Type} [ToRouteExt Mode S F I]
    (method path : String) (f : F) : RouteExt S (AppFrame.State.WithCtx (Validated I) S) :=
  { method
    path
    middleware := RouteExt.validateCps (ToRouteExt.validate (Mode := Mode) (F := F))
    handle := fun w req => ToRouteExt.handle (Mode := Mode) f w.inner req w.ctx.val }

/-- Build a plain-text `RouteExt` from a function returning `String` or `IO String`. -/
public def RouteExt.text {S F I : Type} [ToRouteExt TextMode S F I]
    (method path : String) (f : F) : RouteExt S (AppFrame.State.WithCtx (Validated I) S) :=
  RouteExt.fromFn TextMode method path f

/-- Build a JSON `RouteExt` from a function returning `α` or `IO α`. -/
public def RouteExt.json {S F I : Type} [ToRouteExt JsonMode S F I]
    (method path : String) (f : F) : RouteExt S (AppFrame.State.WithCtx (Validated I) S) :=
  RouteExt.fromFn JsonMode method path f

end AppFrame.HTTP
